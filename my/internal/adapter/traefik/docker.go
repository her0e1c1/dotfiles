package traefik

import (
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/docker"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
)

const (
	formatFlag   = "--format"
	Name         = "traefik"
	proxyNetwork = "traefik"
	networkLabel = "my.traefik=true"
	configLabel  = "my.traefik.config"
	configMount  = "/etc/traefik/dynamic"
)

type Instance struct {
	ID   string
	Port tcp.Port
}

func Inspect(ctx context.Context, dir string) (Instance, error) {
	const format = `{{.ID}} {{.State}} {{.Label "` + configLabel + `"}}`
	row, err := docker.Output(ctx, "ps", "--all", "--no-trunc", "--filter", "name=^/"+Name+"$",
		formatFlag, format)
	if err != nil || row == "" {
		return Instance{}, err
	}
	id, details, _ := strings.Cut(row, " ")
	state, config, _ := strings.Cut(details, " ")
	if config != dir || config == "" {
		return Instance{}, errors.New("my traefik: existing traefik container is not managed by this configuration")
	}
	if docker.State(state) != docker.Running {
		return Instance{}, fmt.Errorf("my traefik: existing traefik container is %s", state)
	}
	address, err := docker.Output(ctx, "port", id, "80/tcp")
	if err != nil {
		return Instance{}, err
	}
	number, local := strings.CutPrefix(address, "127.0.0.1:")
	port, err := tcp.ParsePort(number)
	if !local || err != nil {
		return Instance{}, fmt.Errorf("my traefik: unexpected published address %q", address)
	}
	return Instance{id, port}, nil
}

func Launch(ctx context.Context, dir string, port tcp.Port) (string, error) {
	system, err := docker.Output(ctx, "info", formatFlag, "{{.OperatingSystem}}")
	if err != nil {
		return "", err
	}
	network, err := findNetwork(ctx, false)
	if err != nil {
		return "", err
	}
	if network == "" {
		if _, err = docker.Output(ctx, "network", "create", "--label", networkLabel, proxyNetwork); err != nil {
			return "", err
		}
	}
	id, err := docker.Output(ctx, runArgs(dir, port, system)...)
	if err != nil && network == "" {
		err = errors.Join(err, RemoveNetwork(ctx))
	}
	return id, err
}

func runArgs(dir string, port tcp.Port, system string) []string {
	args := []string{
		"run", "-d", "--rm", "--name", Name, "--label", configLabel + "=" + dir,
		"--network", proxyNetwork, "-v", dir + ":" + configMount + ":ro", "-p", "127.0.0.1:" + port.String() + ":80",
	}
	if !strings.Contains(system, "Docker Desktop") {
		args = append(args, "--add-host=host.docker.internal:host-gateway")
	}
	return append(args, "traefik:v3", "--entrypoints.web.address=:80", "--providers.file.directory="+configMount,
		"--providers.file.watch=true", "--providers.providersThrottleDuration=200ms")
}

func Stop(ctx context.Context, instance Instance) error {
	if instance.ID == "" {
		return nil
	}
	_, err := docker.Output(ctx, "rm", "--force", instance.ID)
	return err
}

func findNetwork(ctx context.Context, managed bool) (string, error) {
	args := []string{"network", "ls", "--quiet", "--no-trunc", "--filter", "name=^" + proxyNetwork + "$"}
	if managed {
		args = append(args, "--filter", "label="+networkLabel)
	}
	return docker.Output(ctx, args...)
}

func RemoveNetwork(ctx context.Context) error {
	id, err := findNetwork(ctx, true)
	if err != nil || id == "" {
		return err
	}
	attached, err := networkEndpoints(ctx, id)
	if err != nil || len(attached) != 0 {
		return err
	}
	_, err = docker.Output(ctx, "network", "rm", id)
	return err
}

type networkEndpoint struct {
	Name       string `json:"name"`
	EndpointID string `json:"endpointId"`
}

func networkEndpoints(ctx context.Context, network string) (map[string]networkEndpoint, error) {
	raw, err := docker.Output(ctx, "network", "inspect", formatFlag, "{{json .Containers}}", network)
	if err != nil {
		return nil, err
	}
	var attached map[string]networkEndpoint
	if err = json.Unmarshal([]byte(raw), &attached); err != nil {
		return nil, fmt.Errorf("my traefik: reading network endpoints: %w", err)
	}
	return attached, nil
}

func ConnectContainer(ctx context.Context, id string) (string, error) {
	attached, err := networkEndpoints(ctx, proxyNetwork)
	if err != nil || attached[id].EndpointID != "" {
		return "", err
	}
	if _, err = docker.Output(ctx, "network", "connect", proxyNetwork, id); err != nil {
		return "", err
	}
	attached, err = networkEndpoints(ctx, proxyNetwork)
	if endpoint := attached[id].EndpointID; endpoint != "" {
		return endpoint, nil
	}
	_, rollback := docker.Output(context.WithoutCancel(ctx), "network", "disconnect", proxyNetwork, id)
	return "", errors.Join(errors.New("my traefik: cannot verify container on the traefik network"), err, rollback)
}

func DisconnectContainer(ctx context.Context, id, endpoint string) error {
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
	_, err = docker.Output(ctx, "network", "disconnect", network, id)
	return err
}

func CheckContainer(ctx context.Context, id, name string) error {
	attached, err := networkEndpoints(ctx, proxyNetwork)
	if err != nil {
		return err
	}
	if entry := attached[id]; entry.EndpointID == "" || entry.Name != name {
		return fmt.Errorf("my traefik: %s is no longer running under that name on the traefik network", name)
	}
	return nil
}
