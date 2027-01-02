package docker

import (
	"cmp"
	"context"
	"encoding/json"
	"fmt"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/tcp"
)

const (
	formatFlag  = "--format"
	noTruncFlag = "--no-trunc"
	running     = "running"
)

type container struct {
	id, name, service, directory  string
	pwd                           string
	state, health, image, started string
	exitCode                      int
	here                          bool
	ports                         []port
	mounts                        []mount
}

type mount struct {
	Type        string `json:"type"`
	Name        string `json:"name"`
	Source      string `json:"source"`
	Destination string `json:"destination"`
	RW          bool   `json:"rw"`
}

type readFunc func(context.Context, string, ...string) (string, error)

type port struct {
	host, target string
	local        bool
}

type binding struct {
	HostIP   string `json:"hostIp"`
	HostPort string `json:"hostPort"`
}

func loadContainers(ctx context.Context, read readFunc, all bool) ([]container, error) {
	list := []string{"ps", "--quiet", noTruncFlag}
	if all {
		list = append(list, "--all")
	} else {
		list = append(list, "--filter", "status=running")
	}
	ids, err := read(ctx, "docker", list...)
	if err != nil || ids == "" {
		return nil, err
	}
	const format = `{"id":{{json .Id}},"name":{{json .Name}},"state":{{json .State.Status}},` +
		`"health":{{with index .State "Health"}}{{json .Status}}{{else}}""{{end}},` +
		`"exitCode":{{json .State.ExitCode}},"started":{{json .State.StartedAt}},` +
		`"image":{{json .Config.Image}},"mounts":{{json .Mounts}},` +
		`{{with index .Config "Labels"}}` +
		`"project":{{json (index . "com.docker.compose.project")}},` +
		`"service":{{json (index . "com.docker.compose.service")}},` +
		`"directory":{{json (index . "com.docker.compose.project.working_dir")}},` +
		`"pwd":{{json (index . "com.github.her0e1c1.dotfiles.pwd")}},{{end}}` +
		`"ports":{{json .NetworkSettings.Ports}}}`
	args := append([]string{"container", "inspect", formatFlag, format}, strings.Fields(ids)...)
	data, err := read(ctx, "docker", args...)
	if err != nil {
		return nil, err
	}
	return parseContainers(data, all)
}

func parseContainers(data string, all bool) ([]container, error) {
	var containers []container
	for line := range strings.SplitSeq(data, "\n") {
		var info struct {
			ID        string               `json:"id"`
			Name      string               `json:"name"`
			State     string               `json:"state"`
			Health    string               `json:"health"`
			ExitCode  int                  `json:"exitCode"`
			Started   string               `json:"started"`
			Image     string               `json:"image"`
			Mounts    []mount              `json:"mounts"`
			Project   string               `json:"project"`
			Service   string               `json:"service"`
			Directory string               `json:"directory"`
			PWD       string               `json:"pwd"`
			Ports     map[string][]binding `json:"ports"`
		}
		if err := json.Unmarshal([]byte(line), &info); err != nil {
			return nil, fmt.Errorf("my docker: reading container details: %w", err)
		}
		if !all && info.State != running {
			continue
		}
		service := strings.Trim(info.Project+"/"+info.Service, "/")
		containers = append(containers, container{
			id:        info.ID,
			name:      strings.TrimPrefix(info.Name, "/"),
			service:   strings.Join(strings.Fields(service), " "),
			directory: info.Directory,
			pwd:       info.PWD,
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

func publishedPorts(bindings map[string][]binding) []port {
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
