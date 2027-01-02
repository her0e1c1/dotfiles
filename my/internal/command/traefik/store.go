package traefik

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

	"github.com/her0e1c1/dotfiles/my/internal/adapter/traefik"
	"github.com/her0e1c1/dotfiles/my/internal/util/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
)

type route struct {
	Host      string   `json:"host"`
	Port      tcp.Port `json:"port,string"`
	Root      string   `json:"root"`
	Container string   `json:"container,omitempty"`
	ID        string   `json:"id,omitempty"`
	Owner     int      `json:"owner,omitempty"`
}

func (r *route) address() string {
	return cmp.Or(r.Container, "host.docker.internal") + ":" + r.Port.String()
}

func (r *route) url(port tcp.Port) string {
	return "http://" + r.Host + ":" + port.String()
}

type registry struct {
	Endpoint string            `json:"endpoint"`
	Routes   []route           `json:"routes"`
	Links    map[string]string `json:"links"`
}

func configDir() string {
	return fsutil.InHome(".config/my/traefik/dynamic")
}

func statePath() string {
	return fsutil.InHome(".config/my/traefik/routes.json")
}

func (s *registry) config() string {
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

func (s *registry) save() error {
	data, err := json.MarshalIndent(s, "", "  ")
	if err != nil {
		return err
	}
	path := filepath.Join(configDir(), "routes.toml")
	prev, err := os.ReadFile(filepath.Clean(path))
	if err != nil && !errors.Is(err, os.ErrNotExist) {
		return err
	}
	if err := fsutil.ReplaceFile(path, s.config(), nil, 0o600); err != nil {
		return err
	}
	if err := fsutil.ReplaceFile(statePath(), string(data)+"\n", nil, 0o600); err != nil {
		return errors.Join(err, fsutil.ReplaceFile(path, string(prev), nil, 0o600))
	}
	return nil
}

func (s *registry) read() error {
	data, err := os.ReadFile(statePath())
	if err != nil && !errors.Is(err, os.ErrNotExist) {
		return err
	}
	if err == nil {
		if err := json.Unmarshal(data, s); err != nil {
			return fmt.Errorf("my traefik: reading registered routes: %w", err)
		}
	}
	return nil
}

func (s *registry) load(endpoint string) error {
	if err := s.read(); err != nil {
		return err
	}
	return s.prepare(endpoint)
}

func (s *registry) prepare(endpoint string) error {
	if s.Endpoint != "" && s.Endpoint != endpoint && len(s.Routes)+len(s.Links) > 0 {
		return fmt.Errorf("my traefik: switch Docker back to %s to manage these routes", s.Endpoint)
	}
	s.Endpoint = endpoint
	if s.Links == nil {
		s.Links = make(map[string]string)
	}
	before := len(s.Routes)
	s.Routes = slices.DeleteFunc(s.Routes, func(r route) bool {
		return r.Owner > 0 && errors.Is(syscall.Kill(r.Owner, 0), syscall.ESRCH)
	})
	if len(s.Routes) != before {
		return s.save()
	}
	return nil
}

func (t controller) withState(ctx context.Context, fn func(*registry) error) error {
	if err := os.MkdirAll(configDir(), 0o700); err != nil {
		return err
	}
	return fsutil.WithLock(statePath(), func() error {
		if err := t.Check(ctx); err != nil {
			return err
		}
		var state registry
		if err := state.load(t.Endpoint()); err != nil {
			return err
		}
		return fn(&state)
	})
}

func (s *registry) checkRoute(r *route) error {
	for _, existing := range s.Routes {
		if existing.Host == r.Host && (existing.address() != r.address() || existing.ID != r.ID) {
			return fmt.Errorf("my traefik: %s already points to %s. Use --host or remove the old route",
				r.Host, existing.address())
		}
	}
	return nil
}

func (s *registry) add(ctx context.Context, r *route) error {
	if err := s.checkRoute(r); err != nil {
		return err
	}
	var endpoint string
	if r.ID != "" {
		var err error
		endpoint, err = traefik.ConnectContainer(ctx, r.ID)
		if err != nil {
			return err
		}
		if endpoint != "" {
			s.Links[r.ID] = endpoint
		}
	}
	if !slices.ContainsFunc(s.Routes, func(old route) bool { return old.Host == r.Host }) {
		s.Routes = append(s.Routes, *r)
		slices.SortFunc(s.Routes, func(a, b route) int { return cmp.Compare(a.Host, b.Host) })
	}
	err := s.save()
	if err != nil && endpoint != "" {
		return errors.Join(err, traefik.DisconnectContainer(ctx, r.ID, endpoint))
	}
	return err
}

func (s *registry) remove(ctx context.Context, selected []route) error {
	s.Routes = slices.DeleteFunc(s.Routes, func(r route) bool { return slices.Contains(selected, r) })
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
		if err := traefik.DisconnectContainer(ctx, id, endpoint); err != nil {
			failures = append(failures, err)
		} else {
			delete(s.Links, id)
		}
	}
	return errors.Join(s.save(), errors.Join(failures...))
}
