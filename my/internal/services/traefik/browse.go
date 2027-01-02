package traefik

import (
	"context"
	"errors"
	"fmt"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/list"

	"github.com/her0e1c1/dotfiles/my/internal/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
)

func (o *options) routes(
	ctx context.Context, t controller, query string, whileStopped bool,
) (proxyInstance, []route, error) {
	var instance proxyInstance
	var routes []route
	err := t.withState(ctx, func(s *registry) error {
		var err error
		instance, err = inspectProxy(ctx, configDir())
		routes = s.Routes
		return err
	})
	if err != nil {
		return proxyInstance{}, nil, err
	}
	if instance.id == "" && !whileStopped {
		return proxyInstance{}, nil, errors.New("my traefik: stopped. Run 'my traefik start'")
	}
	routes, err = matchingRoutes(ctx, routes, query, o.here)
	return instance, routes, err
}

func (o *options) choose(ctx context.Context, t controller, action, query string) error {
	instance, routes, err := o.routes(ctx, t, query, action == removeAction)
	if err != nil {
		return err
	}
	return t.chooseRoute(ctx, o.pick, instance, routes, action, query)
}

func matchingRoutes(ctx context.Context, routes []route, query string, here bool) ([]route, error) {
	var root string
	if here {
		var err error
		root, _, _, err = projectAt(ctx, ".")
		if err != nil {
			return nil, err
		}
	}
	q := strings.ToLower(query)
	return slices.DeleteFunc(routes, func(r route) bool {
		return here && r.Root != root || !strings.Contains(strings.ToLower(r.Host+" "+r.address()), q)
	}), nil
}

type routeTable struct {
	instance proxyInstance
	routes   []route
}

func (routeTable) Header() []string {
	return []string{"URL", "TYPE", "TARGET", "PROJECT"}
}

func (t routeTable) Rows() [][]string {
	rows := make([][]string, len(t.routes))
	for n, r := range t.routes {
		kind := "host"
		if r.ID != "" {
			kind = dockerAction
		}
		address := r.Host
		if t.instance.id != "" {
			address = r.url(t.instance.port)
		}
		rows[n] = []string{address, kind, r.address(), strings.Join(strings.Fields(r.Root), " ")}
	}
	return rows
}

func (t controller) chooseRoute(ctx context.Context, pick picker.Picker, i proxyInstance, routes []route,
	action, query string,
) error {
	if len(routes) == 0 {
		return errors.New("my traefik: no matching routes")
	}
	if len(routes) > 1 || query == "" {
		header, rows := list.Format(routeTable{i, routes})
		menu := routeMenu(action)
		menu.Header += "\n" + header
		result, err := pick.Choose(ctx, rows, menu)
		if err != nil {
			return err
		}
		selected := make([]route, len(result.Indices))
		for n, index := range result.Indices {
			selected[n] = routes[index]
		}
		routes = selected
		if result.Key == picker.CopyKey {
			action = copyAction
		}
	}
	if action == removeAction {
		return t.withState(ctx, func(s *registry) error {
			return s.remove(ctx, routes)
		})
	}
	address := routes[0].url(i.port)
	if action == copyAction {
		return desktop.Copy(ctx, strings.NewReader(address))
	}
	return desktop.OpenURL(ctx, address)
}

func routeMenu(action string) *picker.Menu {
	if action == removeAction {
		m := picker.History("traefik rm", nil)
		m.Header = picker.MultiSelectHeader + "   Enter: remove"
		m.Multi = true
		return m
	}
	if action != copyAction {
		action = openAction
	}
	m := picker.Records("Traefik")
	m.Keys = []string{picker.CopyKey}
	m.Header = "Enter: " + action + "   Ctrl-Y: copy"
	return m
}

func (i proxyInstance) doctor(ctx context.Context, routes []route) error {
	if err := i.status(len(routes)); err != nil {
		return err
	}
	if err := checkContainer(ctx, i.id, proxyName); err != nil {
		return err
	}
	var problems []error
	for _, r := range routes {
		code, err := i.probe(ctx, &r)
		if err != nil {
			problems = append(problems, fmt.Errorf("%s -> %s: %w", r.Host, r.address(), err))
		} else if _, err := fmt.Printf("%s -> %s (HTTP %s)\n", r.url(i.port), r.address(), code); err != nil {
			return err
		}
	}
	return errors.Join(problems...)
}

func (i proxyInstance) probe(ctx context.Context, r *route) (string, error) {
	if r.ID != "" {
		if err := checkContainer(ctx, r.ID, r.Container); err != nil {
			return "", err
		}
	}
	code, err := process.Output(ctx, "curl", "-q", "--noproxy", "*", "-sS", "-I", "-o", "/dev/null", "-w", "%{http_code}",
		"--max-time", "4", "-H", "Host: "+r.Host+":"+i.port, "http://127.0.0.1:"+i.port+"/")
	if err != nil {
		return "", err
	}
	switch code {
	case "502", "503", "504":
		return "", fmt.Errorf("HTTP %s. Check the app's listening address and port from the traefik network", code)
	}
	return code, nil
}

func RegisteredRoutes(root string) (map[string]string, error) {
	var s registry
	if err := s.read(); err != nil {
		return nil, err
	}
	routes := make(map[string]string)
	for _, r := range s.Routes {
		if r.Root == root {
			routes[r.Host] = r.address()
		}
	}
	return routes, nil
}

func OpenRegistered(ctx context.Context, pick picker.Picker, host string) error {
	t, err := localController(ctx)
	if err != nil {
		return err
	}
	var o options
	o.pick, o.here = pick, true
	return o.choose(ctx, t, openAction, host)
}
