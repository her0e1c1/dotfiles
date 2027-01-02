package traefik

import (
	"cmp"
	"context"
	"fmt"
	"slices"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/traefik"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
)

const defaultPort tcp.Port = 8888

func (s *registry) start(ctx context.Context, port tcp.Port) (traefik.Instance, error) {
	instance, err := traefik.Inspect(ctx, configDir())
	if err != nil {
		return traefik.Instance{}, err
	}
	if instance.ID != "" {
		if port != 0 && port != instance.Port {
			return traefik.Instance{}, fmt.Errorf("my traefik: already on 127.0.0.1:%s, requested %s. "+
				"Run 'my traefik stop' first", instance.Port, port)
		}
		return instance, nil
	}
	port = cmp.Or(port, defaultPort)
	if slices.ContainsFunc(s.Routes, func(r route) bool { return r.ID == "" && r.Port == port }) {
		return traefik.Instance{}, fmt.Errorf("my traefik: a host route targets %s. Start on a different port", port)
	}
	id, err := traefik.Launch(ctx, configDir(), port)
	return traefik.Instance{ID: id, Port: port}, err
}
