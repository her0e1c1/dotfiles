package main

import (
	"context"
	"fmt"
	"os"
	"slices"
	"strings"

	"golang.org/x/term"
)

func pickDockerContainers(ctx context.Context, containers []dockerContainer, multi bool) ([]dockerContainer, error) {
	header, rows, err := dockerRows(ctx, containers)
	if err != nil {
		return nil, err
	}
	for i := range rows {
		rows[i] = containers[i].id + "\t" + rows[i]
	}
	mode, prompt := "--no-multi", "Docker > "
	if multi {
		mode, prompt = "--multi", "Docker rm > "
		header = markHeader + "\n" + header
	}
	result, err := fzfOutput(ctx, rows, "\n", mode, "--prompt", prompt, "--delimiter", `\t`, "--with-nth=2..",
		"--header", "Ctrl-V: logs   Ctrl-Y: copy name\n"+header,
		"--preview", "docker logs --tail 30 {1} 2>&1", "--preview-window", "down,40%,hidden,wrap,follow",
		"--bind", previewBinding, "--expect", copyKey)
	if fzfCanceled(err) {
		return nil, nil
	}
	if err != nil {
		return nil, err
	}
	return dockerSelection(ctx, containers, rows, result, multi)
}

func dockerSelection(
	ctx context.Context, containers []dockerContainer, rows, result []string, multi bool,
) ([]dockerContainer, error) {
	const singleSelection = 2
	if len(result) < singleSelection || (!multi && len(result) != singleSelection) {
		return nil, errSelection
	}
	var selected []dockerContainer
	var names []string
	for _, row := range result[1:] {
		i := slices.Index(rows, row)
		if i < 0 {
			return nil, errSelection
		}
		selected = append(selected, containers[i])
		names = append(names, containers[i].name)
	}
	switch result[0] {
	case copyKey:
		return nil, copyToClipboard(ctx, strings.NewReader(strings.Join(names, "\n")))
	case "":
		return selected, nil
	default:
		return nil, errSelection
	}
}

func (c *dockerContainer) pickAction(ctx context.Context, query string, local bool) (string, error) {
	actions := slices.DeleteFunc(dockerActions(), func(a dockerAction) bool {
		return !c.supports(a.name, query, local)
	})
	rows := make([]string, len(actions))
	for i, a := range actions {
		if a.name == dockerOpen || a.name == dockerCopy {
			if ports := c.localPorts(query); len(ports) == 1 {
				a.short = portURL(ports[0].host)
			}
		}
		rows[i] = fmt.Sprintf("%-8s %s", a.name, a.short)
	}
	i, err := pickIndex(ctx, rows, c.name)
	if err != nil || i < 0 {
		return "", err
	}
	return actions[i].name, nil
}

func (opts *dockerOptions) perform(
	ctx context.Context, c *dockerContainer, action, query string, target dockerTarget,
) error {
	switch action {
	case dockerLogs:
		return c.logs(ctx, opts.since)
	case "shell":
		return c.shell(ctx)
	case "cd":
		return changeDirectory(c.directory, false)
	case dockerOpen, dockerCopy:
		return c.usePort(ctx, action, query)
	case dockerInfo:
		return c.info(ctx)
	case "stop", "restart":
		return changeContainers(ctx, action, target, []dockerContainer{*c})
	case dockerExec:
		return c.exec(ctx, opts.child)
	}
	return errSelection
}

func (c *dockerContainer) exec(ctx context.Context, child []string) error {
	args := []string{dockerExec, "-i"}
	if term.IsTerminal(int(os.Stdin.Fd())) && term.IsTerminal(int(os.Stdout.Fd())) {
		args = append(args, "-t")
	}
	args = append(args, c.id)
	cmd := subprocess(ctx, "docker", append(args, child...)...)
	cmd.Stdin, cmd.Stdout = os.Stdin, os.Stdout
	cmd.Env = append(cmd.Environ(), "DOCKER_CLI_HINTS=false")
	return cmd.Run()
}

func (c *dockerContainer) shell(ctx context.Context) error {
	return run(ctx, "docker", "exec", "--detach-keys", "ctrl-q,q", "-it", c.id, "sh")
}

func (c *dockerContainer) logs(ctx context.Context, since string) error {
	args := []string{"logs", "--tail", "100"}
	if since != "" {
		args = []string{"logs", "--since", since}
	}
	if c.state == dockerRunning {
		args = append(args, "--follow")
	}
	return run(ctx, "docker", append(args, c.id)...)
}

func (c *dockerContainer) usePort(ctx context.Context, action, query string) error {
	ports := c.localPorts(query)
	i := 0
	if len(ports) > 1 {
		var err error
		i, err = pickIndex(ctx, portMappings(ports), "Host → container")
		if err != nil || i < 0 {
			return err
		}
	}
	if action == dockerCopy {
		return copyToClipboard(ctx, strings.NewReader(portURL(ports[i].host)))
	}
	return openPort(ctx, ports[i].host)
}

func portMappings(ports []dockerPort) []string {
	rows := make([]string, len(ports))
	for i, p := range ports {
		rows[i] = p.host + "→" + p.target
	}
	return rows
}

func changeContainers(ctx context.Context, action string, target dockerTarget, containers []dockerContainer) error {
	args := []string{action}
	prompt := "Stop this container? [y/N] "
	switch action {
	case "restart":
		prompt = "Restart this container? [y/N] "
	case dockerRemove:
		args = append(args, dockerForce)
		prompt = "Force-remove the selected containers and discard their writable layers? Volumes stay intact. [y/N] "
	}
	var preview strings.Builder
	for i := range containers {
		c := &containers[i]
		preview.WriteString("  " + c.name + "  " + c.status() + "  " + c.id + "\n")
		args = append(args, c.id)
	}
	return runDockerMaintenance(ctx, target, preview.String()+prompt, [][]string{args})
}
