package traefik

import (
	"context"
	"errors"
	"syscall"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/services/port"
)

func ActiveRoutes(ctx context.Context) []port.Route {
	var state registry
	if state.read() != nil || len(state.Routes) == 0 {
		return nil
	}
	const lookupTimeout = 2 * time.Second
	lookup, cancel := context.WithTimeout(ctx, lookupTimeout)
	defer cancel()
	instance, err := inspectProxy(lookup, configDir())
	if err != nil || instance.id == "" {
		return nil
	}
	var routes []port.Route
	for _, r := range state.Routes {
		if r.Owner > 0 && errors.Is(syscall.Kill(r.Owner, 0), syscall.ESRCH) {
			continue
		}
		routes = append(routes, port.Route{URL: r.url(instance.port), Port: r.Port, Container: r.Container})
	}
	return routes
}
