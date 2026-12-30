package main

import (
	"cmp"
	"context"
	"encoding/json"
	"fmt"
	"path/filepath"
	"slices"
	"strings"
)

func chooseTraefikContainer(ctx context.Context, query, port string, here bool) (dockerContainer, string, error) {
	containers, err := runningContainers(ctx, output)
	if err != nil {
		return dockerContainer{}, "", err
	}
	choices, err := selectTraefikContainers(ctx, containers, query, here)
	if err != nil || len(choices) == 0 {
		return dockerContainer{}, "", err
	}
	c := &choices[0]
	if port == "" {
		port, err = chooseTraefikPort(ctx, c)
		if err != nil || port == "" {
			return dockerContainer{}, "", err
		}
	}
	return *c, port, nil
}

func selectTraefikContainers(ctx context.Context, containers []dockerContainer,
	query string, here bool,
) ([]dockerContainer, error) {
	containers = slices.DeleteFunc(containers, func(c dockerContainer) bool { return c.name == traefikName })
	if here {
		root, _, _, err := traefikProject(ctx, ".")
		if err != nil {
			return nil, err
		}
		local := map[string]bool{root: true}
		containers = slices.DeleteFunc(containers, func(c dockerContainer) bool {
			dir := c.directory
			if !filepath.IsAbs(dir) {
				return true
			}
			if _, seen := local[dir]; !seen {
				local[dir] = cmp.Or(checkoutAt(ctx, dir).root, filepath.Clean(dir)) == root
			}
			return !local[dir]
		})
	}
	var opts dockerOptions
	return opts.selectMatches(ctx, containers, traefikDocker, query, true)
}

func chooseTraefikPort(ctx context.Context, c *dockerContainer) (string, error) {
	const format = `{{json (index .Config "ExposedPorts")}}`
	raw, err := output(ctx, "docker", "container", "inspect", dockerFormat, format, c.id)
	if err != nil {
		return "", err
	}
	var exposed map[string]json.RawMessage
	if err = json.Unmarshal([]byte(raw), &exposed); err != nil {
		return "", fmt.Errorf("my traefik: reading exposed ports: %w", err)
	}
	ports := traefikPorts(exposed, c.ports)
	switch len(ports) {
	case 0:
		return "", fmt.Errorf("my traefik: no declared TCP port for %s. Specify --port PORT", c.name)
	case 1:
		return ports[0], nil
	default:
		i, err := pickIndex(ctx, ports, c.name+" TCP")
		if err != nil || i < 0 {
			return "", err
		}
		return ports[i], nil
	}
}

func traefikPorts(exposed map[string]json.RawMessage, published []dockerPort) []string {
	var ports []string
	for key := range exposed {
		if port, tcp := strings.CutSuffix(key, "/tcp"); tcp {
			ports = append(ports, port)
		}
	}
	for _, p := range published {
		ports = append(ports, p.target)
	}
	ports = slices.DeleteFunc(ports, func(port string) bool {
		_, valid := parsePort(port)
		return !valid
	})
	slices.SortFunc(ports, func(a, b string) int { return cmp.Or(cmp.Compare(len(a), len(b)), cmp.Compare(a, b)) })
	return slices.Compact(ports)
}
