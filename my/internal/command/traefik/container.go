package traefik

import (
	"cmp"
	"context"
	"encoding/json"
	"fmt"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/docker"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/traefik"
	dockercmd "github.com/her0e1c1/dotfiles/my/internal/command/docker"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
)

func chooseContainer(
	ctx context.Context, pick fzf.Picker, query, port string, here bool,
) (dockercmd.Selection, string, error) {
	var root string
	if here {
		var err error
		root, _, _, err = projectAt(ctx, ".")
		if err != nil {
			return dockercmd.Selection{}, "", err
		}
	}
	c, err := dockercmd.ChooseRunning(ctx, pick, query, traefik.Name, root)
	if err != nil || c.ID == "" {
		return dockercmd.Selection{}, "", err
	}
	if port == "" {
		port, err = choosePort(ctx, pick, &c)
		if err != nil {
			return dockercmd.Selection{}, "", err
		}
	}
	return c, port, nil
}

func choosePort(ctx context.Context, pick fzf.Picker, c *dockercmd.Selection) (string, error) {
	exposed, err := docker.ExposedPorts(ctx, c.ID)
	if err != nil {
		return "", err
	}
	ports := targetPorts(exposed, c.TargetPorts)
	switch len(ports) {
	case 0:
		return "", fmt.Errorf("my traefik: no declared TCP port for %s. Specify --port PORT", c.Name)
	case 1:
		return ports[0], nil
	default:
		return pick.One(ctx, ports, fzf.Plain(c.Name+" TCP", "choose"))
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
