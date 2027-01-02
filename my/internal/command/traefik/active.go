package traefik

import (
	"context"
	"errors"
	"syscall"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/traefik"
	"github.com/her0e1c1/dotfiles/my/internal/command/port"
)

func ActiveRoutes(ctx context.Context) []port.Route {
	var state registry
	if state.read() != nil || len(state.Routes) == 0 {
		return nil
	}
	const lookupTimeout = 2 * time.Second
	lookup, cancel := context.WithTimeout(ctx, lookupTimeout)
	defer cancel()
	instance, err := traefik.Inspect(lookup, configDir())
	if err != nil || instance.ID == "" {
		return nil
	}
	var routes []port.Route
	for _, r := range state.Routes {
		if r.Owner > 0 && errors.Is(syscall.Kill(r.Owner, 0), syscall.ESRCH) {
			continue
		}
		routes = append(routes, port.Route{URL: r.url(instance.Port), Port: r.Port, Container: r.Container})
	}
	return routes
}
