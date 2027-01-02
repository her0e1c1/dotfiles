package docker

import (
	"context"
	"strings"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/docker"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
)

type Published struct {
	Name, Label, Directory string
	Ports                  []Mapping
	Logs, Shell, Stop      func(context.Context) error
}

type Mapping struct {
	Host, Target tcp.Port
}

func (m Mapping) String() string { return m.Host.String() + "→" + m.Target.String() }

func PublishedContainers(ctx context.Context) []Published {
	const lookupTimeout = 2 * time.Second
	lookup, cancel := context.WithTimeout(ctx, lookupTimeout)
	defer cancel()
	target, err := docker.InspectTarget(lookup)
	if err != nil || !target.Local() {
		return nil
	}
	containers, err := loadContainers(lookup, process.QuietOutput, false)
	if err != nil {
		return nil
	}
	return published(target, containers)
}

func published(target docker.Target, containers []container) []Published {
	result := make([]Published, len(containers))
	for i := range containers {
		c := &containers[i]
		label := c.name
		if c.service != "" {
			label = c.service + " (" + c.name + ")"
		}
		var mappings []Mapping
		for _, p := range c.localPorts("") {
			mappings = append(mappings, p.Mapping)
		}
		result[i] = Published{
			Name: c.name, Label: label, Directory: c.directory, Ports: mappings,
			Logs:  func(ctx context.Context) error { return docker.Logs(ctx, c.id, "", c.state == docker.Running) },
			Shell: func(ctx context.Context) error { return docker.Shell(ctx, c.id) },
			Stop: func(ctx context.Context) error {
				if err := target.Check(ctx); err != nil {
					return err
				}
				return docker.Stop(ctx, c.id)
			},
		}
	}
	return result
}

type ProjectContainer struct {
	Name, Status, Ports string
	Actions             func(context.Context) error
}

func ProjectContainers(
	ctx context.Context, pick fzf.Picker, sh shell.Shell,
	root string) ([]ProjectContainer, error,
) {
	target, err := docker.InspectTarget(ctx)
	if err != nil || !target.Local() {
		return nil, err
	}
	containers, err := loadContainers(ctx, process.QuietOutput, true)
	if err != nil {
		return nil, err
	}
	containers = inProject(ctx, containers, root)
	opts := newOptions(pick, sh)
	var result []ProjectContainer
	for i := range containers {
		c := &containers[i]
		result = append(result, ProjectContainer{
			Name: c.name, Status: c.status(), Ports: strings.Join(portMappings(c.ports), ", "),
			Actions: func(ctx context.Context) error {
				action, err := c.pickAction(ctx, pick, "", true)
				if err != nil {
					return err
				}
				if err := target.Check(ctx); err != nil {
					return err
				}
				return opts.perform(ctx, c, action, "", target)
			},
		})
	}
	return result, nil
}
