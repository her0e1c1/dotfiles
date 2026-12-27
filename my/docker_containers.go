package main

import (
	"cmp"
	"context"
	"encoding/json"
	"fmt"
	"slices"
	"strings"
)

type dockerContainer struct {
	id, name, service, directory string
	ports                        []dockerPort
}

type dockerPort struct {
	host, target string
	local        bool
}

type dockerBinding struct {
	HostIP   string `json:"hostIp"`
	HostPort string `json:"hostPort"`
}

func runningContainers(
	ctx context.Context, read func(context.Context, string, ...string) (string, error),
) ([]dockerContainer, error) {
	ids, err := read(ctx, "docker", "ps", "--quiet", "--no-trunc", "--filter", "status=running")
	if err != nil || ids == "" {
		return nil, err
	}
	const format = `{"id":{{json .Id}},"name":{{json .Name}},"state":{{json .State.Status}},` +
		`"project":{{json (index .Config.Labels "com.docker.compose.project")}},` +
		`"service":{{json (index .Config.Labels "com.docker.compose.service")}},` +
		`"directory":{{json (index .Config.Labels "com.docker.compose.project.working_dir")}},` +
		`"ports":{{json .NetworkSettings.Ports}}}`
	args := append([]string{"container", "inspect", "--format", format}, strings.Fields(ids)...)
	data, err := read(ctx, "docker", args...)
	if err != nil {
		return nil, err
	}
	return parseDockerContainers(data)
}

func parseDockerContainers(data string) ([]dockerContainer, error) {
	var containers []dockerContainer
	for line := range strings.SplitSeq(data, "\n") {
		var info struct {
			ID        string                     `json:"id"`
			Name      string                     `json:"name"`
			State     string                     `json:"state"`
			Project   string                     `json:"project"`
			Service   string                     `json:"service"`
			Directory string                     `json:"directory"`
			Ports     map[string][]dockerBinding `json:"ports"`
		}
		if err := json.Unmarshal([]byte(line), &info); err != nil {
			return nil, fmt.Errorf("my docker: reading container details: %w", err)
		}
		if info.State != "running" {
			continue
		}
		service := strings.Trim(info.Project+"/"+info.Service, "/")
		containers = append(containers, dockerContainer{
			id:        info.ID,
			name:      strings.TrimPrefix(info.Name, "/"),
			service:   strings.Join(strings.Fields(service), " "),
			directory: info.Directory,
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
