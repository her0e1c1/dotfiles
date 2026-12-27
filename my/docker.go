package main

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"net/url"
	"os/exec"
	"path/filepath"
	"slices"
	"strings"

	"github.com/spf13/cobra"
)

const dockerOpen = "open"

type dockerAction struct{ name, short string }

func dockerActions() []dockerAction {
	return []dockerAction{
		{"logs", "Follow logs starting with the last 100 lines"},
		{"shell", "Start sh in the container (detach with Ctrl-Q, Q)"},
		{"cd", "Enter the local Compose project directory"},
		{dockerOpen, "Open a published TCP port at http://localhost on a local Docker host"},
	}
}

func dockerCommand() *cobra.Command {
	const search = `Search running containers by project, service or container name (case-insensitive).
A number matches an exact published TCP host port. A single match skips
the container picker. Without a query, pick in fzf. Ctrl-P toggles the last
30 lines of logs.`
	command := &cobra.Command{
		Use:     "docker [--] [query]",
		Aliases: []string{"d"},
		Short:   "Find a running container and choose an action",
		Long:    search + "\n\nChoose an action after selecting a container, or run a subcommand directly.",
		Example: `  my docker 3000
  my docker logs shop/api
  my docker shell db
  my docker cd 3000
  my docker open frontend`,
		Args: cobra.MaximumNArgs(1),
		RunE: runDocker,
	}
	for _, action := range dockerActions() {
		command.AddCommand(&cobra.Command{
			Use:   action.name + " [query]",
			Short: action.short,
			Long:  action.short + ".\n\n" + search,
			Args:  cobra.MaximumNArgs(1),
			RunE:  runDocker,
		})
	}
	return command
}

func runDocker(cmd *cobra.Command, args []string) error {
	ctx := cmd.Context()
	action, query := cmd.Name(), strings.Join(args, "")
	containers, err := runningContainers(ctx)
	if err != nil {
		return err
	}
	if len(containers) == 0 && query == "" {
		_, err = fmt.Fprintln(cmd.ErrOrStderr(), "No running containers.")
		return err
	}
	if action == dockerOpen && !localDocker(ctx) {
		return errors.New("my docker open: a local Docker connection is required")
	}
	choices := slices.DeleteFunc(containers, func(c dockerContainer) bool {
		return !c.matches(query) || !c.supports(action, query)
	})
	if len(choices) == 0 {
		return noDockerMatch(action, query)
	}
	i, err := pickContainer(ctx, choices, query)
	if err != nil || i < 0 {
		return err
	}
	return choices[i].perform(ctx, action, query)
}

func noDockerMatch(action, query string) error {
	message := "my docker: no running container"
	if query != "" {
		message += fmt.Sprintf(" matching %q", query)
	}
	switch action {
	case "cd":
		message += " with an existing local Compose project directory"
	case dockerOpen:
		message += " with a published TCP port accessible on localhost"
	}
	return errors.New(message)
}

func localDocker(ctx context.Context) bool {
	host, err := quietOutput(ctx, "docker", "context", "inspect", "--format", `{{ (index .Endpoints "docker").Host }}`)
	if err != nil {
		return false
	}
	endpoint, err := url.Parse(host)
	if err != nil {
		return false
	}
	if endpoint.Scheme == "unix" {
		return true
	}
	switch endpoint.Hostname() {
	case "localhost", "127.0.0.1", "::1":
		return endpoint.Scheme == "tcp"
	}
	return false
}

func (c *dockerContainer) supports(action, query string) bool {
	switch action {
	case "cd":
		return filepath.IsAbs(c.directory) && directory(c.directory)
	case dockerOpen:
		return len(c.localPorts(query)) > 0
	}
	return true
}

func pickDocker(ctx context.Context, rows []string, prompt string, options ...string) (int, error) {
	args := append([]string{"--no-multi", "--prompt", prompt + " > "}, options...)
	selected, err := fzf(ctx, rows, "\n", args...)
	if exit, ok := errors.AsType[*exec.ExitError](err); ok && (exit.ExitCode() == 1 || exit.ExitCode() == interruptExit) {
		return -1, nil
	}
	if err != nil {
		return -1, err
	}
	return slices.Index(rows, selected[0]), nil
}

func pickContainer(ctx context.Context, containers []dockerContainer, query string) (int, error) {
	if query != "" && len(containers) == 1 {
		return 0, nil
	}
	rows := make([]string, len(containers))
	for i, c := range containers {
		mappings := portMappings(c.ports)
		rows[i] = fmt.Sprintf("%s\t%-22s %-18s %s", c.id, cmp.Or(c.service, "-"),
			cmp.Or(strings.Join(mappings, ", "), "-"), c.name)
	}
	return pickDocker(ctx, rows, "Docker", "--delimiter", `\t`, "--with-nth=2..",
		"--header", "PROJECT/SERVICE        PORTS              CONTAINER    Ctrl-P: logs",
		"--preview", "docker logs --tail 30 {1} 2>&1", "--preview-window", "down,40%,hidden,wrap,follow",
		"--bind", "ctrl-p:toggle-preview")
}

func (c *dockerContainer) pickAction(ctx context.Context, query string) (string, error) {
	actions := slices.DeleteFunc(dockerActions(), func(a dockerAction) bool {
		return !c.supports(a.name, query) || (a.name == dockerOpen && !localDocker(ctx))
	})
	rows := make([]string, len(actions))
	for i, a := range actions {
		if a.name == dockerOpen {
			a.short = "Choose a published TCP port to open"
			if ports := c.localPorts(query); len(ports) == 1 {
				a.short = "Open http://localhost:" + ports[0].host
			}
		}
		rows[i] = fmt.Sprintf("%-6s %s", a.name, a.short)
	}
	i, err := pickDocker(ctx, rows, c.name)
	if err != nil || i < 0 {
		return "", err
	}
	return actions[i].name, nil
}

func (c *dockerContainer) perform(ctx context.Context, action, query string) error {
	if action == "docker" {
		var err error
		action, err = c.pickAction(ctx, query)
		if err != nil || action == "" {
			return err
		}
	}
	switch action {
	case "logs":
		return run(ctx, "docker", "logs", "--tail", "100", "--follow", c.id)
	case "shell":
		return run(ctx, "docker", "exec", "--detach-keys", "ctrl-q,q", "-it", c.id, "sh")
	case "cd":
		return changeDirectory(c.directory, false)
	case dockerOpen:
		return c.open(ctx, query)
	}
	return errSelection
}

func (c *dockerContainer) open(ctx context.Context, query string) error {
	ports := c.localPorts(query)
	i := 0
	if len(ports) > 1 {
		var err error
		i, err = pickDocker(ctx, portMappings(ports), "Host → container")
		if err != nil || i < 0 {
			return err
		}
	}
	return openPort(ctx, dockerOpen, ports[i].host)
}

func portMappings(ports []dockerPort) []string {
	rows := make([]string, len(ports))
	for i, p := range ports {
		rows[i] = p.host + "→" + p.target
	}
	return rows
}
