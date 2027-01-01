package traefik

import (
	"context"
	"errors"
	"fmt"
	"os"
	"slices"
	"strings"
	"text/tabwriter"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
)

func (t controller) browse(ctx context.Context, pick picker.Picker, action, query string, here bool) error {
	var instance proxyInstance
	var routes []route
	err := t.withState(ctx, func(s *registry) error {
		var err error
		instance, err = inspectProxy(ctx, configDir())
		routes = s.Routes
		return err
	})
	if err != nil {
		return err
	}
	if instance.id == "" && action != removeAction {
		return errors.New("my traefik: stopped. Run 'my traefik start'")
	}
	if action == "logs" {
		return process.Run(ctx, "docker", "logs", "--tail", "100", "--follow", instance.id)
	}
	routes, err = matchingRoutes(ctx, routes, query, here)
	if err != nil {
		return err
	}
	switch action {
	case doctorAction:
		return instance.doctor(ctx, routes)
	case cli.ListAction:
		return instance.list(routes)
	default:
		return t.chooseRoute(ctx, pick, instance, routes, action, query)
	}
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

func (i proxyInstance) rows(routes []route) []string {
	rows := make([]string, len(routes))
	for n, r := range routes {
		kind := "host"
		if r.ID != "" {
			kind = dockerAction
		}
		address := r.Host
		if i.id != "" {
			address = r.url(i.port)
		}
		rows[n] = strings.Join([]string{address, kind, r.address(), strings.Join(strings.Fields(r.Root), " ")}, "\t")
	}
	return rows
}

func (i proxyInstance) list(routes []route) error {
	const padding = 2
	out := tabwriter.NewWriter(os.Stdout, 0, 0, padding, ' ', 0)
	for _, row := range append([]string{"URL\tTYPE\tTARGET\tPROJECT"}, i.rows(routes)...) {
		if _, err := fmt.Fprintln(out, row); err != nil {
			return err
		}
	}
	return out.Flush()
}

func (t controller) chooseRoute(ctx context.Context, pick picker.Picker, i proxyInstance, routes []route,
	action, query string,
) error {
	if len(routes) == 0 {
		return errors.New("my traefik: no matching routes")
	}
	if len(routes) > 1 || query == "" {
		picked, key, err := pickRoutes(ctx, pick, picker.Rows(i.rows(routes), routes), action)
		if picker.Canceled(err) {
			return nil
		}
		if err != nil {
			return err
		}
		routes = picked
		if key == picker.CopyKey {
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
		return shell.Copy(ctx, strings.NewReader(address))
	}
	return shell.OpenURL(ctx, address)
}

func pickRoutes(
	ctx context.Context, pick picker.Picker, items picker.Items[route], action string,
) ([]route, string, error) {
	if action == removeAction {
		m := picker.History("traefik rm", nil)
		m.Header = picker.MultiSelectHeader + "   Enter: remove"
		return picker.Choose(ctx, pick, items, m, true)
	}
	if action != copyAction {
		action = "open"
	}
	m := picker.Records("Traefik")
	m.Keys = []string{picker.CopyKey}
	m.Header = "Enter: " + action + "   Ctrl-Y: copy"
	return picker.Choose(ctx, pick, items, m, false)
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
	return t.browse(ctx, pick, "open", host, true)
}
