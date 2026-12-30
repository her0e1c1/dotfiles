package docker

import (
	"context"
	"strings"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/process"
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
