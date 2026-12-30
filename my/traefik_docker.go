package main

import (
	"cmp"
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"slices"
	"strings"
)

const (
	traefikName         = "traefik"
	traefikNetwork      = "traefik"
	traefikNetworkLabel = "my.traefik=true"
	traefikConfigLabel  = "my.traefik.config"
	traefikMount        = "/etc/traefik/dynamic"
)

type traefikInstance struct {
	id, port string
}

func inspectTraefik(ctx context.Context, dir string) (traefikInstance, error) {
	const format = `{{.ID}} {{.State}} {{.Label "` + traefikConfigLabel + `"}}`
	row, err := output(ctx, "docker", "ps", "--all", dockerNoTrunc, "--filter", "name=^/"+traefikName+"$",
		dockerFormat, format)
	if err != nil || row == "" {
		return traefikInstance{}, err
	}
	id, details, _ := strings.Cut(row, " ")
	state, config, _ := strings.Cut(details, " ")
	if config != dir || config == "" {
		return traefikInstance{}, errors.New("my traefik: existing traefik container is not managed by this configuration")
	}
	if state != dockerRunning {
		return traefikInstance{}, fmt.Errorf("my traefik: existing traefik container is %s", state)
	}
	address, err := output(ctx, "docker", "port", id, "80/tcp")
	if err != nil {
		return traefikInstance{}, err
	}
	port, local := strings.CutPrefix(address, "127.0.0.1:")
	if _, valid := parsePort(port); !local || !valid {
		return traefikInstance{}, fmt.Errorf("my traefik: unexpected published address %q", address)
	}
	return traefikInstance{id, port}, nil
}

func (s *traefikState) start(ctx context.Context, port string) (traefikInstance, error) {
	instance, err := inspectTraefik(ctx, traefikDir())
	if err != nil {
		return traefikInstance{}, err
	}
	if instance.id != "" {
		if port != "" && port != instance.port {
			return traefikInstance{}, fmt.Errorf("my traefik: already on 127.0.0.1:%s, requested %s. "+
				"Run 'my traefik stop' first", instance.port, port)
		}
		return instance, nil
	}
	port = cmp.Or(port, "8888")
	if slices.ContainsFunc(s.Routes, func(r traefikRoute) bool { return r.ID == "" && r.Port == port }) {
		return traefikInstance{}, fmt.Errorf("my traefik: a host route targets %s. Start on a different port", port)
	}
	id, err := launchTraefik(ctx, traefikDir(), port)
	return traefikInstance{id, port}, err
}

func launchTraefik(ctx context.Context, dir, port string) (string, error) {
	system, err := output(ctx, "docker", "info", dockerFormat, "{{.OperatingSystem}}")
	if err != nil {
		return "", err
	}
	network, err := findTraefikNetwork(ctx, false)
	if err != nil {
		return "", err
	}
	if network == "" {
		if _, err = output(ctx, "docker", "network", "create", "--label", traefikNetworkLabel, traefikNetwork); err != nil {
			return "", err
		}
	}
	id, err := output(ctx, "docker", traefikRunArgs(dir, port, system)...)
	if err != nil && network == "" {
		err = errors.Join(err, removeTraefikNetwork(ctx))
	}
	return id, err
}

func traefikRunArgs(dir, port, system string) []string {
	args := []string{
		"run", "-d", "--rm", "--name", traefikName, "--label", traefikConfigLabel + "=" + dir,
		"--network", traefikNetwork, "-v", dir + ":" + traefikMount + ":ro", "-p", "127.0.0.1:" + port + ":80",
	}
	if !strings.Contains(system, "Docker Desktop") {
		args = append(args, "--add-host=host.docker.internal:host-gateway")
	}
	return append(args, "traefik:v3", "--entrypoints.web.address=:80", "--providers.file.directory="+traefikMount,
		"--providers.file.watch=true", "--providers.providersThrottleDuration=200ms")
}

func stopTraefik(ctx context.Context, instance traefikInstance) error {
	if instance.id == "" {
		return nil
	}
	_, err := output(ctx, "docker", dockerRemove, dockerForce, instance.id)
	return err
}

func findTraefikNetwork(ctx context.Context, managed bool) (string, error) {
	args := []string{"network", "ls", "--quiet", dockerNoTrunc, "--filter", "name=^" + traefikNetwork + "$"}
	if managed {
		args = append(args, "--filter", "label="+traefikNetworkLabel)
	}
	return output(ctx, "docker", args...)
}

func removeTraefikNetwork(ctx context.Context) error {
	id, err := findTraefikNetwork(ctx, true)
	if err != nil || id == "" {
		return err
	}
	attached, err := traefikEndpoints(ctx, id)
	if err != nil || len(attached) != 0 {
		return err
	}
	_, err = output(ctx, "docker", "network", dockerRemove, id)
	return err
}

type traefikEndpoint struct {
	Name       string `json:"name"`
	EndpointID string `json:"endpointId"`
}

func traefikEndpoints(ctx context.Context, network string) (map[string]traefikEndpoint, error) {
	raw, err := output(ctx, "docker", "network", "inspect", dockerFormat, "{{json .Containers}}", network)
	if err != nil {
		return nil, err
	}
	var attached map[string]traefikEndpoint
	if err = json.Unmarshal([]byte(raw), &attached); err != nil {
		return nil, fmt.Errorf("my traefik: reading network endpoints: %w", err)
	}
	return attached, nil
}

func connectTraefikContainer(ctx context.Context, id string) (string, error) {
	attached, err := traefikEndpoints(ctx, traefikNetwork)
	if err != nil || attached[id].EndpointID != "" {
		return "", err
	}
	if _, err = output(ctx, "docker", "network", "connect", traefikNetwork, id); err != nil {
		return "", err
	}
	attached, err = traefikEndpoints(ctx, traefikNetwork)
	if endpoint := attached[id].EndpointID; endpoint != "" {
		return endpoint, nil
	}
	_, rollback := output(context.WithoutCancel(ctx), "docker", "network", "disconnect", traefikNetwork, id)
	return "", errors.Join(errors.New("my traefik: cannot verify container on the traefik network"), err, rollback)
}

func disconnectTraefikContainer(ctx context.Context, id, endpoint string) error {
	if endpoint == "" {
		return nil
	}
	network, err := findTraefikNetwork(ctx, false)
	if err != nil || network == "" {
		return err
	}
	attached, err := traefikEndpoints(ctx, network)
	if err != nil || attached[id].EndpointID != endpoint {
		return err
	}
	_, err = output(ctx, "docker", "network", "disconnect", network, id)
	return err
}

func checkTraefikContainer(ctx context.Context, id, name string) error {
	attached, err := traefikEndpoints(ctx, traefikNetwork)
	if err != nil {
		return err
	}
	if entry := attached[id]; entry.EndpointID == "" || entry.Name != name {
		return fmt.Errorf("my traefik: %s is no longer running under that name on the traefik network", name)
	}
	return nil
}
