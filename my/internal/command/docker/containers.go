package docker

import (
	"cmp"
	"context"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/docker"
	"github.com/her0e1c1/dotfiles/my/internal/core/tcp"
)

const running = "running"

type container struct {
	id, name, service, directory  string
	workdir                       string
	state, health, image, started string
	exitCode                      int
	here                          bool
	ports                         []port
	mounts                        []docker.Mount
}

type port struct {
	host, target string
	local        bool
}

func loadContainers(ctx context.Context, read docker.Reader, all bool) ([]container, error) {
	details, err := docker.InspectContainers(ctx, read, all)
	if err != nil {
		return nil, err
	}
	var containers []container
	for i := range details {
		info := &details[i]
		if !all && info.State != running {
			continue
		}
		service := strings.Trim(info.Project+"/"+info.Service, "/")
		containers = append(containers, container{
			id:        info.ID,
			name:      strings.TrimPrefix(info.Name, "/"),
			service:   strings.Join(strings.Fields(service), " "),
			directory: info.Directory,
			workdir:   info.Workdir,
			here:      false,
			state:     info.State,
			health:    info.Health,
			exitCode:  info.ExitCode,
			started:   info.Started,
			image:     info.Image,
			mounts:    info.Mounts,
			ports:     publishedPorts(info.Ports),
		})
	}
	slices.SortFunc(containers, func(a, b container) int {
		return cmp.Or(cmp.Compare(a.service, b.service), cmp.Compare(a.name, b.name))
	})
	return containers, nil
}

func publishedPorts(bindings map[string][]docker.Binding) []port {
	var ports []port
	for key, addresses := range bindings {
		target, isTCP := strings.CutSuffix(key, "/tcp")
		if !isTCP {
			continue
		}
		for _, binding := range addresses {
			if _, valid := tcp.ParsePort(binding.HostPort); !valid {
				continue
			}
			local := false
			switch binding.HostIP {
			case "", "0.0.0.0", "::", "127.0.0.1", "::1":
				local = true
			}
			ports = append(ports, port{binding.HostPort, target, local})
		}
	}
	slices.SortFunc(ports, func(a, b port) int {
		return cmp.Or(cmp.Compare(len(a.host), len(b.host)), cmp.Compare(a.host, b.host), cmp.Compare(a.target, b.target))
	})
	return slices.Compact(ports)
}

func (c *container) matches(query string) bool {
	if tcp.PortQuery(query) {
		return slices.ContainsFunc(c.ports, func(p port) bool { return p.host == query })
	}
	q := strings.ToLower(query)
	return strings.Contains(strings.ToLower(c.name), q) || strings.Contains(strings.ToLower(c.service), q)
}

func (c *container) localPorts(query string) []port {
	var ports []port
	for _, p := range c.ports {
		if p.local && (!tcp.PortQuery(query) || p.host == query) {
			ports = append(ports, p)
		}
	}
	return ports
}
