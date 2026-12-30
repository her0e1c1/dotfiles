package main

import (
	"context"
	"errors"
	"fmt"
	"os"
	"slices"
	"strings"
	"text/tabwriter"
)

func (t dockerTarget) browseTraefik(ctx context.Context, action, query string, here bool) error {
	var instance traefikInstance
	var routes []traefikRoute
	err := t.withTraefik(ctx, func(s *traefikState) error {
		var err error
		instance, err = inspectTraefik(ctx, traefikDir())
		routes = s.Routes
		return err
	})
	if err != nil {
		return err
	}
	if instance.id == "" && action != dockerRemove {
		return errors.New("my traefik: stopped. Run 'my traefik start'")
	}
	if action == dockerLogs {
		return run(ctx, "docker", "logs", "--tail", "100", "--follow", instance.id)
	}
	routes, err = matchingRoutes(ctx, routes, query, here)
	if err != nil {
		return err
	}
	switch action {
	case traefikDoctor:
		return instance.doctor(ctx, routes)
	case dockerList:
		return instance.list(routes)
	default:
		return t.chooseRoute(ctx, instance, routes, action, query)
	}
}

func matchingRoutes(ctx context.Context, routes []traefikRoute, query string, here bool) ([]traefikRoute, error) {
	var root string
	if here {
		var err error
		root, _, _, err = traefikProject(ctx, ".")
		if err != nil {
			return nil, err
		}
	}
	q := strings.ToLower(query)
	return slices.DeleteFunc(routes, func(r traefikRoute) bool {
		return here && r.Root != root || !strings.Contains(strings.ToLower(r.Host+" "+r.address()), q)
	}), nil
}

func (i traefikInstance) rows(routes []traefikRoute) []string {
	rows := make([]string, len(routes))
	for n, r := range routes {
		kind := "host"
		if r.ID != "" {
			kind = traefikDocker
		}
		address := r.Host
		if i.id != "" {
			address = r.url(i.port)
		}
		rows[n] = strings.Join([]string{address, kind, r.address(), strings.Join(strings.Fields(r.Root), " ")}, "\t")
	}
	return rows
}

func (i traefikInstance) list(routes []traefikRoute) error {
	const padding = 2
	out := tabwriter.NewWriter(os.Stdout, 0, 0, padding, ' ', 0)
	for _, row := range append([]string{"URL\tTYPE\tTARGET\tPROJECT"}, i.rows(routes)...) {
		if _, err := fmt.Fprintln(out, row); err != nil {
			return err
		}
	}
	return out.Flush()
}

func (t dockerTarget) chooseRoute(ctx context.Context, i traefikInstance, routes []traefikRoute,
	action, query string,
) error {
	if len(routes) == 0 {
		return errors.New("my traefik: no matching routes")
	}
	if len(routes) > 1 || query == "" {
		picked, copyRequested, err := pickTraefikRoutes(ctx, i.rows(routes), action)
		if fzfCanceled(err) {
			return nil
		}
		if err != nil {
			return err
		}
		routes = valuesAt(routes, picked)
		if copyRequested {
			action = dockerCopy
		}
	}
	if action == dockerRemove {
		return t.withTraefik(ctx, func(s *traefikState) error {
			return s.remove(ctx, routes)
		})
	}
	address := routes[0].url(i.port)
	if action == dockerCopy {
		return copyToClipboard(ctx, strings.NewReader(address))
	}
	return openURL(ctx, address)
}

func pickTraefikRoutes(ctx context.Context, rows []string, action string) ([]int, bool, error) {
	if action == dockerRemove {
		indices, err := pickIndices(ctx, rows, "traefik rm", nil, "--multi", "--header", multiSelectHeader+"   Enter: remove")
		return indices, false, err
	}
	if action != dockerCopy {
		action = dockerOpen
	}
	result, err := fzfOutput(ctx, rows, "\x00", "--read0", "--print0", "--no-multi", "--expect", copyKey,
		"--prompt", "Traefik > ", "--header", "Enter: "+action+"   Ctrl-Y: copy")
	if err != nil {
		return nil, false, err
	}
	return keyedSelection(rows, result, false)
}

func (i traefikInstance) doctor(ctx context.Context, routes []traefikRoute) error {
	if err := i.status(len(routes)); err != nil {
		return err
	}
	if err := checkTraefikContainer(ctx, i.id, traefikName); err != nil {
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

func (i traefikInstance) probe(ctx context.Context, r *traefikRoute) (string, error) {
	if r.ID != "" {
		if err := checkTraefikContainer(ctx, r.ID, r.Container); err != nil {
			return "", err
		}
	}
	code, err := output(ctx, "curl", "-q", "--noproxy", "*", "-sS", "-I", "-o", "/dev/null", "-w", "%{http_code}",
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
