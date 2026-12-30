package docker

import (
	"context"
	"fmt"
	"os"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/her0e1c1/dotfiles/my/internal/tcp"
	"golang.org/x/term"
)

func pickContainers(ctx context.Context, containers []container, multi bool) ([]container, error) {
	header, rows, err := containerRows(ctx, containers)
	if err != nil {
		return nil, err
	}
	for i := range rows {
		rows[i] = containers[i].id + "\t" + rows[i]
	}
	mode, prompt := "--no-multi", "Docker > "
	if multi {
		mode, prompt = "--multi", "Docker rm > "
		header = fzf.MarkHeader + "\n" + header
	}
	result, err := fzf.Output(ctx, rows, "\n", mode, "--prompt", prompt, "--delimiter", `\t`, "--with-nth=2..",
		"--header", "Ctrl-V: logs   Ctrl-Y: copy name\n"+header,
		"--preview", "docker logs --tail 30 {1} 2>&1", "--preview-window", "down,40%,hidden,wrap,follow",
		"--bind", fzf.PreviewBinding, "--expect", fzf.CopyKey)
	if fzf.Canceled(err) {
		return nil, nil
	}
	if err != nil {
		return nil, err
	}
	indices, copyRequested, err := fzf.KeyedSelection(rows, result, multi)
	if err != nil {
		return nil, err
	}
	if !copyRequested {
		return fzf.ValuesAt(containers, indices), nil
	}
	names := make([]string, len(indices))
	for i, index := range indices {
		names[i] = containers[index].name
	}
	return nil, shell.Copy(ctx, strings.NewReader(strings.Join(names, "\n")))
}

func (c *container) pickAction(ctx context.Context, query string, local bool) (string, error) {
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
	i, err := fzf.PickIndex(ctx, rows, c.name)
	if err != nil || i < 0 {
		return "", err
	}
	return actions[i].name, nil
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
		return shell.ChangeDirectory(c.directory, false)
	case openAction, copyAction:
		return c.usePort(ctx, action, query)
	case infoAction:
		return c.info(ctx)
	case "stop", "restart":
		return changeContainers(ctx, action, target, []container{*c})
	case execAction:
		return c.exec(ctx, opts.child)
	}
	return fzf.ErrSelection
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

func (c *container) usePort(ctx context.Context, action, query string) error {
	ports := c.localPorts(query)
	i := 0
	if len(ports) > 1 {
		var err error
		i, err = fzf.PickIndex(ctx, portMappings(ports), "Host → container")
		if err != nil || i < 0 {
			return err
		}
	}
	if action == copyAction {
		return shell.Copy(ctx, strings.NewReader(tcp.URL(ports[i].host)))
	}
	return tcp.Open(ctx, ports[i].host)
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
