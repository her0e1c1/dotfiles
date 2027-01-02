package docker

import (
	"context"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/docker"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/util/list"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
	"github.com/samber/lo"
)

func pickContainers(ctx context.Context, pick fzf.Picker, containers []container, multi bool) ([]container, error) {
	table, err := newContainerTable(ctx, containers)
	if err != nil {
		return nil, err
	}
	header, rows := list.Keyed(table, func(i int) string { return containers[i].id })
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
		return lo.Map(result.Indices, func(index, _ int) container { return containers[index] }), nil
	}
	names := lo.Map(result.Indices, func(index, _ int) string { return containers[index].name })
	return nil, desktop.Copy(ctx, strings.NewReader(strings.Join(names, "\n")))
}

func (c *container) pickAction(ctx context.Context, pick fzf.Picker, query string, local bool) (actionName, error) {
	actions := slices.DeleteFunc(containerActions(), func(a actionSpec) bool {
		return !c.supports(a.name, query, local)
	})
	cells := make([][]string, len(actions))
	for i, a := range actions {
		if a.name.needsPort() {
			if ports := c.localPorts(query); len(ports) == 1 {
				a.short = tcp.URL(ports[0].Host)
			}
		}
		cells[i] = []string{string(a.name), a.short}
	}
	index, err := pick.Index(ctx, list.Align(cells), fzf.Plain(c.name, "run"))
	if err != nil {
		return "", err
	}
	return actions[index].name, nil
}

func (opts *options) perform(
	ctx context.Context, c *container, action actionName, query string, target docker.Target,
) error {
	switch action {
	case logsAction:
		return docker.Logs(ctx, c.id, opts.since, c.state == docker.Running)
	case shellAction:
		return docker.Shell(ctx, c.id)
	case cdAction:
		return opts.sh.ChangeDirectory(ctx, c.directory)
	case openAction, copyAction:
		return c.usePort(ctx, opts.pick, action, query)
	case infoAction:
		return c.info(ctx)
	case stopAction, restartAction:
		return changeContainers(ctx, action, target, []container{*c})
	case chooseAction, listAction, execAction, removeAction:
	}
	return fzf.ErrSelection
}

func (c *container) usePort(ctx context.Context, pick fzf.Picker, action actionName, query string) error {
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
		return desktop.Copy(ctx, strings.NewReader(tcp.URL(ports[index].Host)))
	}
	return tcp.Open(ctx, ports[index].Host)
}

func portMappings(ports []port) []string {
	return lo.Map(ports, func(p port, _ int) string { return p.String() })
}

func changeContainers(ctx context.Context, action actionName, target docker.Target, containers []container) error {
	ids := make([]string, len(containers))
	prompt := map[actionName]string{
		stopAction:    "Stop this container? [y/N] ",
		restartAction: "Restart this container? [y/N] ",
		removeAction: "Force-remove the selected containers and discard their writable layers? " +
			"Volumes stay intact. [y/N] ",
	}[action]
	var preview strings.Builder
	for i := range containers {
		c := &containers[i]
		preview.WriteString("  " + c.name + "  " + c.status() + "  " + c.id + "\n")
		ids[i] = c.id
	}
	change := docker.ChangeContainers(string(action), ids)
	return runMaintenance(ctx, target, preview.String()+prompt, []docker.Change{change})
}
