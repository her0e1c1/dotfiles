package docker

import (
	"cmp"
	"context"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/docker"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
)

type container struct {
	id, name, service, directory string
	workdir                      string
	state                        docker.State
	health, image, started       string
	exitCode                     int
	here                         bool
	ports                        []port
	mounts                       []docker.Mount
}

type port struct {
	Mapping

	local bool
}

func loadContainers(ctx context.Context, read docker.Reader, all bool) ([]container, error) {
	details, err := docker.InspectContainers(ctx, read, all)
	if err != nil {
		return nil, err
	}
	var containers []container
	for i := range details {
		info := &details[i]
		if !all && info.State != docker.Running {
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
		number, isTCP := strings.CutSuffix(key, "/tcp")
		target, err := tcp.ParsePort(number)
		if !isTCP || err != nil {
			continue
		}
		for _, binding := range addresses {
			host, err := tcp.ParsePort(binding.HostPort)
			if err != nil {
				continue
			}
			local := false
			switch binding.HostIP {
			case "", "0.0.0.0", "::", "127.0.0.1", "::1":
				local = true
			}
			ports = append(ports, port{Mapping{host, target}, local})
		}
	}
	slices.SortFunc(ports, func(a, b port) int {
		return cmp.Or(cmp.Compare(a.Host, b.Host), cmp.Compare(a.Target, b.Target))
	})
	return slices.Compact(ports)
}

func (c *container) matches(query string) bool {
	if tcp.PortQuery(query) {
		return slices.ContainsFunc(c.ports, func(p port) bool { return p.Host.String() == query })
	}
	q := strings.ToLower(query)
	return strings.Contains(strings.ToLower(c.name), q) || strings.Contains(strings.ToLower(c.service), q)
}

func (c *container) localPorts(query string) []port {
	var ports []port
	for _, p := range c.ports {
		if p.local && (!tcp.PortQuery(query) || p.Host.String() == query) {
			ports = append(ports, p)
		}
	}
	return ports
}
