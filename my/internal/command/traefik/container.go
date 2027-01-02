package traefik

import (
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
	"github.com/samber/lo"
)

func chooseContainer(
	ctx context.Context, pick fzf.Picker, query string, port tcp.Port, here bool,
) (dockercmd.Selection, tcp.Port, error) {
	root, err := hereRoot(ctx, here)
	if err != nil {
		return dockercmd.Selection{}, 0, err
	}
	c, err := dockercmd.ChooseRunning(ctx, pick, query, traefik.Name, root)
	if err != nil || c.ID == "" {
		return dockercmd.Selection{}, 0, err
	}
	if port == 0 {
		port, err = choosePort(ctx, pick, &c)
		if err != nil {
			return dockercmd.Selection{}, 0, err
		}
	}
	return c, port, nil
}

func choosePort(ctx context.Context, pick fzf.Picker, c *dockercmd.Selection) (tcp.Port, error) {
	exposed, err := docker.ExposedPorts(ctx, c.ID)
	if err != nil {
		return 0, err
	}
	ports := targetPorts(exposed, c.TargetPorts)
	switch len(ports) {
	case 0:
		return 0, fmt.Errorf("my traefik: no declared TCP port for %s. Specify --port PORT", c.Name)
	case 1:
		return ports[0], nil
	default:
		rows := lo.Map(ports, func(port tcp.Port, _ int) string { return port.String() })
		index, err := pick.Index(ctx, rows, fzf.Plain(c.Name+" TCP", "choose"))
		if err != nil {
			return 0, err
		}
		return ports[index], nil
	}
}

func targetPorts(exposed map[string]json.RawMessage, published []tcp.Port) []tcp.Port {
	ports := slices.Clone(published)
	for key := range exposed {
		number, isTCP := strings.CutSuffix(key, "/tcp")
		if port, err := tcp.ParsePort(number); isTCP && err == nil {
			ports = append(ports, port)
		}
	}
	slices.Sort(ports)
	return slices.Compact(ports)
}
