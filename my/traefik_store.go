package main

import (
	"cmp"
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"maps"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"syscall"
)

type traefikRoute struct {
	Host      string `json:"host"`
	Port      string `json:"port"`
	Root      string `json:"root"`
	Container string `json:"container,omitempty"`
	ID        string `json:"id,omitempty"`
	Owner     int    `json:"owner,omitempty"`
}

func (r *traefikRoute) address() string {
	return cmp.Or(r.Container, "host.docker.internal") + ":" + r.Port
}

func (r *traefikRoute) url(port string) string {
	return "http://" + r.Host + ":" + port
}

type traefikState struct {
	Endpoint string            `json:"endpoint"`
	Routes   []traefikRoute    `json:"routes"`
	Links    map[string]string `json:"links"`
}

func traefikDir() string {
	return inHome(".config/my/traefik/dynamic")
}

func traefikStatePath() string {
	return inHome(".config/my/traefik/routes.json")
}

func (s *traefikState) config() string {
	const route = "[http.routers.%[1]s]\nrule = %[2]q\nservice = %[1]q\n" +
		"[[http.services.%[1]s.loadBalancer.servers]]\nurl = %[3]q"
	blocks := make([]string, 1, 1+len(s.Routes))
	blocks[0] = "[http]"
	for i, r := range s.Routes {
		name := fmt.Sprintf("route%d", i)
		blocks = append(blocks, fmt.Sprintf(route, name, "Host(`"+r.Host+"`)", "http://"+r.address()))
	}
	return strings.Join(blocks, "\n") + "\n"
}

func (s *traefikState) save() error {
	data, err := json.MarshalIndent(s, "", "  ")
	if err != nil {
		return err
	}
	path := filepath.Join(traefikDir(), "routes.toml")
	prev, err := os.ReadFile(filepath.Clean(path))
	if err != nil && !errors.Is(err, os.ErrNotExist) {
		return err
	}
	if err := replaceFile(path, s.config(), nil, 0o600); err != nil {
		return err
	}
	if err := replaceFile(traefikStatePath(), string(data)+"\n", nil, 0o600); err != nil {
		return errors.Join(err, replaceFile(path, string(prev), nil, 0o600))
	}
	return nil
}

func (s *traefikState) load(endpoint string) error {
	data, err := os.ReadFile(traefikStatePath())
	if err != nil && !errors.Is(err, os.ErrNotExist) {
		return err
	}
	if err == nil {
		if err := json.Unmarshal(data, s); err != nil {
			return fmt.Errorf("my traefik: reading registered routes: %w", err)
		}
	}
	return s.prepare(endpoint)
}

func (s *traefikState) prepare(endpoint string) error {
	if s.Endpoint != "" && s.Endpoint != endpoint && len(s.Routes)+len(s.Links) > 0 {
		return fmt.Errorf("my traefik: switch Docker back to %s to manage these routes", s.Endpoint)
	}
	s.Endpoint = endpoint
	if s.Links == nil {
		s.Links = make(map[string]string)
	}
	before := len(s.Routes)
	s.Routes = slices.DeleteFunc(s.Routes, func(r traefikRoute) bool {
		return r.Owner > 0 && errors.Is(syscall.Kill(r.Owner, 0), syscall.ESRCH)
	})
	if len(s.Routes) != before {
		return s.save()
	}
	return nil
}

func (t dockerTarget) withTraefik(ctx context.Context, fn func(*traefikState) error) error {
	if err := os.MkdirAll(traefikDir(), 0o700); err != nil {
		return err
	}
	return withHistoryLock(traefikStatePath(), func() error {
		if err := t.check(ctx); err != nil {
			return err
		}
		var state traefikState
		if err := state.load(t.endpoint); err != nil {
			return err
		}
		return fn(&state)
	})
}

func (s *traefikState) checkRoute(r *traefikRoute) error {
	for _, existing := range s.Routes {
		if existing.Host == r.Host && (existing.address() != r.address() || existing.ID != r.ID) {
			return fmt.Errorf("my traefik: %s already points to %s. Use --host or remove the old route",
				r.Host, existing.address())
		}
	}
	return nil
}

func (s *traefikState) add(ctx context.Context, r *traefikRoute) error {
	if err := s.checkRoute(r); err != nil {
		return err
	}
	var endpoint string
	if r.ID != "" {
		var err error
		endpoint, err = connectTraefikContainer(ctx, r.ID)
		if err != nil {
			return err
		}
		if endpoint != "" {
			s.Links[r.ID] = endpoint
		}
	}
	if !slices.ContainsFunc(s.Routes, func(old traefikRoute) bool { return old.Host == r.Host }) {
		s.Routes = append(s.Routes, *r)
		slices.SortFunc(s.Routes, func(a, b traefikRoute) int { return cmp.Compare(a.Host, b.Host) })
	}
	err := s.save()
	if err != nil && endpoint != "" {
		return errors.Join(err, disconnectTraefikContainer(ctx, r.ID, endpoint))
	}
	return err
}

func (s *traefikState) remove(ctx context.Context, selected []traefikRoute) error {
	s.Routes = slices.DeleteFunc(s.Routes, func(r traefikRoute) bool { return slices.Contains(selected, r) })
	if err := s.save(); err != nil {
		return err
	}
	unused := maps.Clone(s.Links)
	for _, r := range s.Routes {
		delete(unused, r.ID)
	}
	if len(unused) == 0 {
		return nil
	}
	var failures []error
	for id, endpoint := range unused {
		if err := disconnectTraefikContainer(ctx, id, endpoint); err != nil {
			failures = append(failures, err)
		} else {
			delete(s.Links, id)
		}
	}
	return errors.Join(s.save(), errors.Join(failures...))
}
