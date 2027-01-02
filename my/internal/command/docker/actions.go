package docker

import (
	"context"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/docker"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/cli/list"
	"github.com/her0e1c1/dotfiles/my/internal/core/tcp"
)

func pickContainers(ctx context.Context, pick fzf.Picker, containers []container, multi bool) ([]container, error) {
	table, err := newContainerTable(ctx, containers)
	if err != nil {
		return nil, err
	}
	header, rows := list.Format(table)
	for i := range rows {
		rows[i] = containers[i].id + "\t" + rows[i]
	}
	menu := fzf.Plain("Docker", "choose")
	if multi {
		menu = fzf.Plain("Docker rm", "prompt for confirmation")
	}
	menu.Copy = "name"
	menu.Caption = header
	menu.Preview = fzf.Logs(docker.LogsPreview(fzf.ID))
	menu.Multi = multi
	result, err := pick.Choose(ctx, rows, menu)
	if err != nil {
		return nil, err
	}
	if result.Key != fzf.CopyKey {
		selected := make([]container, len(result.Indices))
		for i, index := range result.Indices {
			selected[i] = containers[index]
		}
		return selected, nil
	}
	names := make([]string, len(result.Indices))
	for i, index := range result.Indices {
		names[i] = containers[index].name
	}
	return nil, desktop.Copy(ctx, strings.NewReader(strings.Join(names, "\n")))
}

func (c *container) pickAction(ctx context.Context, pick fzf.Picker, query string, local bool) (string, error) {
	actions := slices.DeleteFunc(containerActions(), func(a actionSpec) bool {
		return !c.supports(a.name, query, local)
	})
	cells := make([][]string, len(actions))
	for i, a := range actions {
		if a.name == openAction || a.name == copyAction {
			if ports := c.localPorts(query); len(ports) == 1 {
				a.short = tcp.LocalURL(ports[0].host)
			}
		}
		cells[i] = []string{a.name, a.short}
	}
	index, err := pick.Index(ctx, list.Align(cells), fzf.Plain(c.name, "run"))
	if err != nil {
		return "", err
	}
	return actions[index].name, nil
}

func (opts *options) perform(
	ctx context.Context, c *container, action, query string, target docker.Target,
) error {
	switch action {
	case logsAction:
		return docker.Logs(ctx, c.id, opts.since, c.state == running)
	case "shell":
		return docker.Shell(ctx, c.id)
	case "cd":
		return opts.sh.ChangeDirectory(ctx, c.directory)
	case openAction, copyAction:
		return c.usePort(ctx, opts.pick, action, query)
	case infoAction:
		return c.info(ctx)
	case "stop", "restart":
		return changeContainers(ctx, action, target, []container{*c})
	}
	return fzf.ErrSelection
}

func (c *container) usePort(ctx context.Context, pick fzf.Picker, action, query string) error {
	ports := c.localPorts(query)
	index := 0
	if len(ports) > 1 {
		var err error
		index, err = pick.Index(ctx, portMappings(ports), fzf.Plain("Host → container", "choose"))
		if err != nil {
			return err
		}
	}
	if action == copyAction {
		return desktop.Copy(ctx, strings.NewReader(tcp.LocalURL(ports[index].host)))
	}
	return desktop.OpenPort(ctx, ports[index].host)
}

func portMappings(ports []port) []string {
	rows := make([]string, len(ports))
	for i, p := range ports {
		rows[i] = p.host + "→" + p.target
	}
	return rows
}

func changeContainers(ctx context.Context, action string, target docker.Target, containers []container) error {
	ids := make([]string, len(containers))
	prompt := "Stop this container? [y/N] "
	switch action {
	case "restart":
		prompt = "Restart this container? [y/N] "
	case removeAction:
		prompt = "Force-remove the selected containers and discard their writable layers? Volumes stay intact. [y/N] "
	}
	var preview strings.Builder
	for i := range containers {
		c := &containers[i]
		preview.WriteString("  " + c.name + "  " + c.status() + "  " + c.id + "\n")
		ids[i] = c.id
	}
	return runMaintenance(ctx, target, preview.String()+prompt, []docker.Change{docker.ChangeContainers(action, ids)})
}
