package traefik

import (
	"cmp"
	"context"
	"encoding/json"
	"fmt"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/docker"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/tcp"
)

func chooseContainer(
	ctx context.Context, pick picker.Picker, query, port string, here bool,
) (docker.Selection, string, error) {
	var root string
	if here {
		var err error
		root, _, _, err = projectAt(ctx, ".")
		if err != nil {
			return docker.Selection{}, "", err
		}
	}
	c, err := docker.ChooseRunning(ctx, pick, query, proxyName, root)
	if err != nil || c.ID == "" {
		return docker.Selection{}, "", err
	}
	if port == "" {
		port, err = choosePort(ctx, pick, &c)
		if err != nil || port == "" {
			return docker.Selection{}, "", err
		}
	}
	return c, port, nil
}

func choosePort(ctx context.Context, pick picker.Picker, c *docker.Selection) (string, error) {
	const format = `{{json (index .Config "ExposedPorts")}}`
	raw, err := process.Output(ctx, "docker", "container", "inspect", formatFlag, format, c.ID)
	if err != nil {
		return "", err
	}
	var exposed map[string]json.RawMessage
	if err = json.Unmarshal([]byte(raw), &exposed); err != nil {
		return "", fmt.Errorf("my traefik: reading exposed ports: %w", err)
	}
	ports := targetPorts(exposed, c.TargetPorts)
	switch len(ports) {
	case 0:
		return "", fmt.Errorf("my traefik: no declared TCP port for %s. Specify --port PORT", c.Name)
	case 1:
		return ports[0], nil
	default:
		port, err := picker.One(ctx, pick, picker.Strings(ports), picker.Plain(c.Name+" TCP"))
		if picker.Canceled(err) {
			return "", nil
		}
		return port, err
	}
}

func targetPorts(exposed map[string]json.RawMessage, published []string) []string {
	var ports []string
	for key := range exposed {
		if port, ok := strings.CutSuffix(key, "/tcp"); ok {
			ports = append(ports, port)
		}
	}
	ports = append(ports, published...)
	ports = slices.DeleteFunc(ports, func(port string) bool {
		_, valid := tcp.ParsePort(port)
		return !valid
	})
	slices.SortFunc(ports, func(a, b string) int { return cmp.Or(cmp.Compare(len(a), len(b)), cmp.Compare(a, b)) })
	return slices.Compact(ports)
}
