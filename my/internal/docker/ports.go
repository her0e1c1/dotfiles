package docker

import (
	"context"
	"strings"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
)

type PortMatch struct {
	Label, Directory, Mappings string
	Logs, Shell                func() error
}

func ForPort(ctx context.Context, number string) []PortMatch {
	const lookupTimeout = 2 * time.Second
	lookup, cancel := context.WithTimeout(ctx, lookupTimeout)
	defer cancel()
	target, err := InspectTarget(lookup)
	if err != nil || !target.Local() {
		return nil
	}
	containers, err := loadContainers(lookup, process.QuietOutput, false)
	if err != nil {
		return nil
	}
	return portMatches(ctx, containers, number)
}

func portMatches(ctx context.Context, containers []container, number string) []PortMatch {
	var matches []PortMatch
	for i := range containers {
		c := &containers[i]
		ports := c.localPorts(number)
		if len(ports) == 0 {
			continue
		}
		label := c.name
		if c.service != "" {
			label = c.service + " (" + c.name + ")"
		}
		matches = append(matches, PortMatch{
			Label: label, Directory: c.directory, Mappings: strings.Join(portMappings(ports), ", "),
			Logs:  func() error { return c.logs(ctx, "") },
			Shell: func() error { return c.shell(ctx) },
		})
	}
	return matches
}

type ProjectContainer struct {
	Name, Status, Ports string
	Actions             func(context.Context) error
}

func ProjectContainers(
	ctx context.Context, pick picker.Picker, sh shell.Session,
	root string) ([]ProjectContainer, error,
) {
	target, err := InspectTarget(ctx)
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
				if err != nil || action == "" {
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
