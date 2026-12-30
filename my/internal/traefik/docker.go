package traefik

import (
	"cmp"
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/tcp"
)

const (
	formatFlag   = "--format"
	proxyName    = "traefik"
	proxyNetwork = "traefik"
	networkLabel = "my.traefik=true"
	configLabel  = "my.traefik.config"
	configMount  = "/etc/traefik/dynamic"
)

type proxyInstance struct {
	id, port string
}

func inspectProxy(ctx context.Context, dir string) (proxyInstance, error) {
	const format = `{{.ID}} {{.State}} {{.Label "` + configLabel + `"}}`
	row, err := process.Output(ctx, "docker", "ps", "--all", "--no-trunc", "--filter", "name=^/"+proxyName+"$",
		formatFlag, format)
	if err != nil || row == "" {
		return proxyInstance{}, err
	}
	id, details, _ := strings.Cut(row, " ")
	state, config, _ := strings.Cut(details, " ")
	if config != dir || config == "" {
		return proxyInstance{}, errors.New("my traefik: existing traefik container is not managed by this configuration")
	}
	if state != "running" {
		return proxyInstance{}, fmt.Errorf("my traefik: existing traefik container is %s", state)
	}
	address, err := process.Output(ctx, "docker", "port", id, "80/tcp")
	if err != nil {
		return proxyInstance{}, err
	}
	port, local := strings.CutPrefix(address, "127.0.0.1:")
	if _, valid := tcp.ParsePort(port); !local || !valid {
		return proxyInstance{}, fmt.Errorf("my traefik: unexpected published address %q", address)
	}
	return proxyInstance{id, port}, nil
}

func (s *registry) start(ctx context.Context, port string) (proxyInstance, error) {
	instance, err := inspectProxy(ctx, configDir())
	if err != nil {
		return proxyInstance{}, err
	}
	if instance.id != "" {
		if port != "" && port != instance.port {
			return proxyInstance{}, fmt.Errorf("my traefik: already on 127.0.0.1:%s, requested %s. "+
				"Run 'my traefik stop' first", instance.port, port)
		}
		return instance, nil
	}
	port = cmp.Or(port, "8888")
	if slices.ContainsFunc(s.Routes, func(r route) bool { return r.ID == "" && r.Port == port }) {
		return proxyInstance{}, fmt.Errorf("my traefik: a host route targets %s. Start on a different port", port)
	}
	id, err := launchProxy(ctx, configDir(), port)
	return proxyInstance{id, port}, err
}

func launchProxy(ctx context.Context, dir, port string) (string, error) {
	system, err := process.Output(ctx, "docker", "info", formatFlag, "{{.OperatingSystem}}")
	if err != nil {
		return "", err
	}
	network, err := findNetwork(ctx, false)
	if err != nil {
		return "", err
	}
	if network == "" {
		if _, err = process.Output(ctx, "docker", "network", "create", "--label", networkLabel, proxyNetwork); err != nil {
			return "", err
		}
	}
	id, err := process.Output(ctx, "docker", runArgs(dir, port, system)...)
	if err != nil && network == "" {
		err = errors.Join(err, removeNetwork(ctx))
	}
	return id, err
}

func runArgs(dir, port, system string) []string {
	args := []string{
		"run", "-d", "--rm", "--name", proxyName, "--label", configLabel + "=" + dir,
		"--network", proxyNetwork, "-v", dir + ":" + configMount + ":ro", "-p", "127.0.0.1:" + port + ":80",
	}
	if !strings.Contains(system, "Docker Desktop") {
		args = append(args, "--add-host=host.docker.internal:host-gateway")
	}
	return append(args, "traefik:v3", "--entrypoints.web.address=:80", "--providers.file.directory="+configMount,
		"--providers.file.watch=true", "--providers.providersThrottleDuration=200ms")
}

func stopProxy(ctx context.Context, instance proxyInstance) error {
	if instance.id == "" {
		return nil
	}
	_, err := process.Output(ctx, "docker", removeAction, "--force", instance.id)
	return err
}

func findNetwork(ctx context.Context, managed bool) (string, error) {
	args := []string{"network", "ls", "--quiet", "--no-trunc", "--filter", "name=^" + proxyNetwork + "$"}
	if managed {
		args = append(args, "--filter", "label="+networkLabel)
	}
	return process.Output(ctx, "docker", args...)
}

func removeNetwork(ctx context.Context) error {
	id, err := findNetwork(ctx, true)
	if err != nil || id == "" {
		return err
	}
	attached, err := networkEndpoints(ctx, id)
	if err != nil || len(attached) != 0 {
		return err
	}
	_, err = process.Output(ctx, "docker", "network", removeAction, id)
	return err
}

type networkEndpoint struct {
	Name       string `json:"name"`
	EndpointID string `json:"endpointId"`
}

func networkEndpoints(ctx context.Context, network string) (map[string]networkEndpoint, error) {
	raw, err := process.Output(ctx, "docker", "network", "inspect", formatFlag, "{{json .Containers}}", network)
	if err != nil {
		return nil, err
	}
	var attached map[string]networkEndpoint
	if err = json.Unmarshal([]byte(raw), &attached); err != nil {
		return nil, fmt.Errorf("my traefik: reading network endpoints: %w", err)
	}
	return attached, nil
}

func connectContainer(ctx context.Context, id string) (string, error) {
	attached, err := networkEndpoints(ctx, proxyNetwork)
	if err != nil || attached[id].EndpointID != "" {
		return "", err
	}
	if _, err = process.Output(ctx, "docker", "network", "connect", proxyNetwork, id); err != nil {
		return "", err
	}
	attached, err = networkEndpoints(ctx, proxyNetwork)
	if endpoint := attached[id].EndpointID; endpoint != "" {
		return endpoint, nil
	}
	_, rollback := process.Output(context.WithoutCancel(ctx), "docker", "network", "disconnect", proxyNetwork, id)
	return "", errors.Join(errors.New("my traefik: cannot verify container on the traefik network"), err, rollback)
}

func disconnectContainer(ctx context.Context, id, endpoint string) error {
	if endpoint == "" {
		return nil
	}
	network, err := findNetwork(ctx, false)
	if err != nil || network == "" {
		return err
	}
	attached, err := networkEndpoints(ctx, network)
	if err != nil || attached[id].EndpointID != endpoint {
		return err
	}
	_, err = process.Output(ctx, "docker", "network", "disconnect", network, id)
	return err
}

func checkContainer(ctx context.Context, id, name string) error {
	attached, err := networkEndpoints(ctx, proxyNetwork)
	if err != nil {
		return err
	}
	if entry := attached[id]; entry.EndpointID == "" || entry.Name != name {
		return fmt.Errorf("my traefik: %s is no longer running under that name on the traefik network", name)
	}
	return nil
}
