package main

import (
	"cmp"
	"context"
	"encoding/json"
	"fmt"
	"slices"
	"strings"
)

const (
	dockerFormat  = "--format"
	dockerNoTrunc = "--no-trunc"
	dockerRunning = "running"
)

type dockerContainer struct {
	id, name, service, directory  string
	state, health, image, started string
	exitCode                      int
	here                          bool
	ports                         []dockerPort
	mounts                        []dockerMount
}

type dockerMount struct {
	Type        string `json:"type"`
	Name        string `json:"name"`
	Source      string `json:"source"`
	Destination string `json:"destination"`
	RW          bool   `json:"rw"`
}

type dockerRead func(context.Context, string, ...string) (string, error)

type dockerPort struct {
	host, target string
	local        bool
}

type dockerBinding struct {
	HostIP   string `json:"hostIp"`
	HostPort string `json:"hostPort"`
}

func runningContainers(ctx context.Context, read dockerRead) ([]dockerContainer, error) {
	return dockerContainers(ctx, read, false)
}

func dockerContainers(ctx context.Context, read dockerRead, all bool) ([]dockerContainer, error) {
	list := []string{"ps", "--quiet", dockerNoTrunc}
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
		`"directory":{{json (index . "com.docker.compose.project.working_dir")}},{{end}}` +
		`"ports":{{json .NetworkSettings.Ports}}}`
	args := append([]string{"container", "inspect", dockerFormat, format}, strings.Fields(ids)...)
	data, err := read(ctx, "docker", args...)
	if err != nil {
		return nil, err
	}
	return parseDockerContainers(data, all)
}

func parseDockerContainers(data string, all bool) ([]dockerContainer, error) {
	var containers []dockerContainer
	for line := range strings.SplitSeq(data, "\n") {
		var info struct {
			ID        string                     `json:"id"`
			Name      string                     `json:"name"`
			State     string                     `json:"state"`
			Health    string                     `json:"health"`
			ExitCode  int                        `json:"exitCode"`
			Started   string                     `json:"started"`
			Image     string                     `json:"image"`
			Mounts    []dockerMount              `json:"mounts"`
			Project   string                     `json:"project"`
			Service   string                     `json:"service"`
			Directory string                     `json:"directory"`
			Ports     map[string][]dockerBinding `json:"ports"`
		}
		if err := json.Unmarshal([]byte(line), &info); err != nil {
			return nil, fmt.Errorf("my docker: reading container details: %w", err)
		}
		if !all && info.State != dockerRunning {
			continue
		}
		service := strings.Trim(info.Project+"/"+info.Service, "/")
		containers = append(containers, dockerContainer{
			id:        info.ID,
			name:      strings.TrimPrefix(info.Name, "/"),
			service:   strings.Join(strings.Fields(service), " "),
			directory: info.Directory,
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
	slices.SortFunc(containers, func(a, b dockerContainer) int {
		return cmp.Or(cmp.Compare(a.service, b.service), cmp.Compare(a.name, b.name))
	})
	return containers, nil
}

func publishedPorts(bindings map[string][]dockerBinding) []dockerPort {
	var ports []dockerPort
	for key, addresses := range bindings {
		target, tcp := strings.CutSuffix(key, "/tcp")
		if !tcp {
			continue
		}
		for _, binding := range addresses {
			if _, valid := parsePort(binding.HostPort); !valid {
				continue
			}
			local := false
			switch binding.HostIP {
			case "", "0.0.0.0", "::", "127.0.0.1", "::1":
				local = true
			}
			ports = append(ports, dockerPort{binding.HostPort, target, local})
		}
	}
	slices.SortFunc(ports, func(a, b dockerPort) int {
		return cmp.Or(cmp.Compare(len(a.host), len(b.host)), cmp.Compare(a.host, b.host), cmp.Compare(a.target, b.target))
	})
	return slices.Compact(ports)
}

func portQuery(query string) bool {
	return query != "" && strings.Trim(query, "0123456789") == ""
}

func (c *dockerContainer) matches(query string) bool {
	if portQuery(query) {
		return slices.ContainsFunc(c.ports, func(p dockerPort) bool { return p.host == query })
	}
	q := strings.ToLower(query)
	return strings.Contains(strings.ToLower(c.name), q) || strings.Contains(strings.ToLower(c.service), q)
}

func (c *dockerContainer) localPorts(query string) []dockerPort {
	var ports []dockerPort
	for _, p := range c.ports {
		if p.local && (!portQuery(query) || p.host == query) {
			ports = append(ports, p)
		}
	}
	return ports
}
