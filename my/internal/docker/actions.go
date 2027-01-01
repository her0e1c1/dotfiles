package docker

import (
	"context"
	"fmt"
	"os"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/her0e1c1/dotfiles/my/internal/tcp"
	"golang.org/x/term"
)

func pickContainers(ctx context.Context, pick picker.Picker, containers []container, multi bool) ([]container, error) {
	header, rows, err := containerRows(ctx, containers)
	if err != nil {
		return nil, err
	}
	for i := range rows {
		rows[i] = containers[i].id + "\t" + rows[i]
	}
	prompt := "Docker"
	if multi {
		prompt = "Docker rm"
		header = picker.MarkHeader + "\n" + header
	}
	menu := picker.Plain(prompt)
	menu.Keys = []string{picker.CopyKey}
	menu.Header = "Ctrl-V: logs   Ctrl-Y: copy name\n" + header
	menu.Preview = picker.Logs("docker logs --tail 30 " + picker.ID + " 2>&1")
	menu.Multi = multi
	result, err := pick.Choose(ctx, rows, menu)
	if picker.Canceled(err) {
		return nil, nil
	}
	if err != nil {
		return nil, err
	}
	if result.Key != picker.CopyKey {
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
	return nil, shell.Copy(ctx, strings.NewReader(strings.Join(names, "\n")))
}

func (c *container) pickAction(ctx context.Context, pick picker.Picker, query string, local bool) (string, error) {
	actions := slices.DeleteFunc(containerActions(), func(a actionSpec) bool {
		return !c.supports(a.name, query, local)
	})
	rows := make([]string, len(actions))
	for i, a := range actions {
		if a.name == openAction || a.name == copyAction {
			if ports := c.localPorts(query); len(ports) == 1 {
				a.short = tcp.URL(ports[0].host)
			}
		}
		rows[i] = fmt.Sprintf("%-8s %s", a.name, a.short)
	}
	index, err := pick.Index(ctx, rows, picker.Plain(c.name))
	if picker.Canceled(err) {
		return "", nil
	}
	if err != nil {
		return "", err
	}
	return actions[index].name, nil
}

func (opts *options) perform(
	ctx context.Context, c *container, action, query string, target Target,
) error {
	switch action {
	case logsAction:
		return c.logs(ctx, opts.since)
	case "shell":
		return c.shell(ctx)
	case "cd":
		return opts.sh.ChangeDirectory(ctx, c.directory)
	case openAction, copyAction:
		return c.usePort(ctx, opts.pick, action, query)
	case infoAction:
		return c.info(ctx)
	case "stop", "restart":
		return changeContainers(ctx, action, target, []container{*c})
	case execAction:
		return c.exec(ctx, opts.child)
	}
	return picker.ErrSelection
}

func (c *container) exec(ctx context.Context, child []string) error {
	args := []string{execAction, "-i"}
	if term.IsTerminal(int(os.Stdin.Fd())) && term.IsTerminal(int(os.Stdout.Fd())) {
		args = append(args, "-t")
	}
	args = append(args, c.id)
	cmd := process.Command(ctx, "docker", append(args, child...)...)
	cmd.Stdin, cmd.Stdout = os.Stdin, os.Stdout
	cmd.Env = append(cmd.Environ(), "DOCKER_CLI_HINTS=false")
	return cmd.Run()
}

func (c *container) shell(ctx context.Context) error {
	return process.Run(ctx, "docker", "exec", "--detach-keys", "ctrl-q,q", "-it", c.id, "sh")
}

func (c *container) logs(ctx context.Context, since string) error {
	args := []string{"logs", "--tail", "100"}
	if since != "" {
		args = []string{"logs", "--since", since}
	}
	if c.state == running {
		args = append(args, "--follow")
	}
	return process.Run(ctx, "docker", append(args, c.id)...)
}

func (c *container) usePort(ctx context.Context, pick picker.Picker, action, query string) error {
	ports := c.localPorts(query)
	index := 0
	if len(ports) > 1 {
		var err error
		index, err = pick.Index(ctx, portMappings(ports), picker.Plain("Host → container"))
		if picker.Canceled(err) {
			return nil
		}
		if err != nil {
			return err
		}
	}
	if action == copyAction {
		return shell.Copy(ctx, strings.NewReader(tcp.URL(ports[index].host)))
	}
	return tcp.Open(ctx, ports[index].host)
}

func portMappings(ports []port) []string {
	rows := make([]string, len(ports))
	for i, p := range ports {
		rows[i] = p.host + "→" + p.target
	}
	return rows
}

func changeContainers(ctx context.Context, action string, target Target, containers []container) error {
	args := []string{action}
	prompt := "Stop this container? [y/N] "
	switch action {
	case "restart":
		prompt = "Restart this container? [y/N] "
	case removeAction:
		args = append(args, forceFlag)
		prompt = "Force-remove the selected containers and discard their writable layers? Volumes stay intact. [y/N] "
	}
	var preview strings.Builder
	for i := range containers {
		c := &containers[i]
		preview.WriteString("  " + c.name + "  " + c.status() + "  " + c.id + "\n")
		args = append(args, c.id)
	}
	return runMaintenance(ctx, target, preview.String()+prompt, [][]string{args})
}
