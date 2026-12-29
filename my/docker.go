package main

import (
	"context"
	"errors"
	"fmt"
	"net/url"
	"os"
	"path/filepath"
	"slices"
	"strings"

	"github.com/spf13/cobra"
)

const (
	dockerCopy   = "copy"
	dockerOpen   = "open"
	dockerLogs   = "logs"
	dockerInfo   = "info"
	dockerList   = "list"
	dockerExec   = "exec"
	dockerRemove = "rm"
)

type dockerAction struct{ name, short string }

func dockerActions() []dockerAction {
	return []dockerAction{
		{dockerLogs, "Follow logs starting with the last 100 lines"},
		{"shell", "Start sh in the container (detach with Ctrl-Q, Q)"},
		{"cd", "Enter the local Compose project directory"},
		{dockerOpen, "Open a local HTTP URL"},
		{dockerCopy, "Copy a local HTTP URL"},
		{dockerInfo, "Show the image, uptime, ports, mounts and project"},
		{"restart", "Restart the container after confirmation"},
		{"stop", "Stop the container after confirmation"},
	}
}

type dockerOptions struct {
	here, all bool
	since     string
	child     []string
}

func dockerCommand() *cobra.Command {
	const search = `Search running containers by project, service or container name (case-insensitive).
A number matches an exact published TCP host port. A single match skips
the container picker. Without a query, pick in fzf. The nearest local Compose
directory containing the current directory comes first, marked with *.
Ctrl-V toggles the last 30 log lines. Ctrl-Y copies the container name and exits.`
	var opts dockerOptions
	command := &cobra.Command{
		Use:     "docker [--] [query]",
		Aliases: []string{"d"},
		Short:   "Find a container, choose an action or manage Docker resources",
		Long:    search + "\n\nChoose an action after selecting a container, or run a subcommand directly.",
		Example: `  my d --here
  my d 3000
  my d list --all
  my d logs --all --since 5m shop/api
  my d exec api -- bin/rails c
  my d shell db
  my d cd 3000
  my d copy frontend
  my d rm --here`,
		Args: cobra.MaximumNArgs(1),
		RunE: opts.run,
	}
	opts.addHere(command)
	for _, action := range append(dockerActions(),
		dockerAction{dockerList, "Print matching containers without opening fzf"},
		dockerAction{dockerExec, "Run a command inside a running container"},
		dockerAction{dockerRemove, "Confirm and force-remove containers" + multiSelectHelp},
	) {
		sub := &cobra.Command{
			Use:   action.name + " [query]",
			Short: action.short,
			Long:  action.short + ".\n\n" + search,
			Args:  cobra.MaximumNArgs(1),
			RunE:  opts.run,
		}
		opts.addHere(sub)
		switch action.name {
		case dockerExec:
			sub.Use += " -- COMMAND [ARG ...]"
			sub.Args = validateDockerExec
			sub.Example = "  my d exec api -- bin/rails c\n  my d exec -- printenv PATH"
		case dockerRemove:
			sub.Long = `Use Tab to select multiple running or stopped containers in fzf.
Enter asks for confirmation before force-removing the selected containers.
This discards their writable layers and keeps their volumes.`
		case dockerList:
			sub.Long = "List matching containers with the current Compose directory marked by *."
		}
		if slices.Contains([]string{dockerList, dockerLogs, dockerInfo}, action.name) {
			sub.Flags().BoolVarP(&opts.all, "all", "a", false, "Include stopped and restarting containers")
		}
		if action.name == dockerLogs {
			sub.Flags().StringVar(&opts.since, "since", "", "Show all logs since a timestamp or duration (e.g. 5m)")
			sub.Long = "Show the last 100 lines unless --since is given. Follow only running containers.\n\n" + search
		}
		command.AddCommand(sub)
	}
	command.AddCommand(dockerMaintenanceCommands()...)
	return command
}

func (opts *dockerOptions) addHere(cmd *cobra.Command) {
	cmd.Flags().BoolVar(&opts.here, "here", false, "Limit results to the nearest local Compose project directory")
}

func validateDockerExec(cmd *cobra.Command, args []string) error {
	dash := cmd.ArgsLenAtDash()
	if dash < 0 || dash > 1 || dash == len(args) || args[dash] == "" {
		return errors.New("expected an optional container query followed by -- COMMAND [ARG ...]")
	}
	return nil
}

func (opts *dockerOptions) run(cmd *cobra.Command, args []string) error {
	ctx, action := cmd.Context(), cmd.Name()
	if action == dockerExec {
		dash := cmd.ArgsLenAtDash()
		args, opts.child = args[:dash], args[dash:]
	}
	query := strings.Join(args, "")
	target, err := dockerTarget(ctx)
	if err != nil {
		return err
	}
	choices, err := opts.choices(ctx, action, query, localDocker(target))
	if err != nil || len(choices) == 0 {
		return err
	}
	if action == dockerList {
		return listDockerContainers(cmd, choices)
	}
	if action == dockerRemove {
		return changeContainers(ctx, action, target, choices)
	}
	if action == "docker" {
		action, err = choices[0].pickAction(ctx, query, localDocker(target))
		if err != nil || action == "" {
			return err
		}
	}
	return opts.perform(ctx, &choices[0], action, query, target)
}

func listDockerContainers(cmd *cobra.Command, containers []dockerContainer) error {
	header, rows, err := dockerRows(cmd.Context(), containers)
	if err != nil {
		return err
	}
	_, err = fmt.Fprintln(cmd.OutOrStdout(), header+"\n"+strings.Join(rows, "\n"))
	return err
}

func (opts *dockerOptions) choices(ctx context.Context, action, query string, local bool) ([]dockerContainer, error) {
	if !local && (opts.here || slices.Contains([]string{dockerOpen, dockerCopy, "cd"}, action)) {
		return nil, errors.New("my docker: a local Docker connection is required")
	}
	containers, err := dockerContainers(ctx, output, opts.here || opts.includeStopped(action))
	if err != nil {
		return nil, err
	}
	if len(containers) == 0 && query == "" && !opts.here {
		message := "No running containers."
		if opts.includeStopped(action) {
			message = "No containers."
		}
		_, err = fmt.Fprintln(os.Stderr, message)
		return nil, err
	}
	return opts.selectMatches(ctx, containers, action, query, local)
}

func locateDockerProjects(containers []dockerContainer, local bool) error {
	if !local {
		for i := range containers {
			containers[i].directory = ""
		}
		return nil
	}
	cwd, err := os.Getwd()
	if err != nil {
		return err
	}
	markDockerProject(containers, cwd)
	return nil
}

func (opts *dockerOptions) includeStopped(action string) bool {
	return opts.all || action == dockerRemove
}

func (opts *dockerOptions) matches(c *dockerContainer, action, query string, local bool) bool {
	if opts.here && !c.here {
		return false
	}
	if !opts.includeStopped(action) && c.state != dockerRunning {
		return false
	}
	return c.matches(query) && c.supports(action, query, local)
}

func (opts *dockerOptions) selectMatches(
	ctx context.Context, containers []dockerContainer, action, query string, local bool,
) ([]dockerContainer, error) {
	if err := locateDockerProjects(containers, local); err != nil {
		return nil, err
	}
	choices := slices.DeleteFunc(containers, func(c dockerContainer) bool {
		return !opts.matches(&c, action, query, local)
	})
	if len(choices) == 0 {
		return nil, opts.noMatch(action, query)
	}
	if action == dockerList || (action != dockerRemove && query != "" && len(choices) == 1) {
		return choices, nil
	}
	return pickDockerContainers(ctx, choices, action == dockerRemove)
}

func (opts *dockerOptions) noMatch(action, query string) error {
	message := "my docker: no running container"
	if opts.includeStopped(action) {
		message = "my docker: no container"
	}
	if query != "" {
		message += fmt.Sprintf(" matching %q", query)
	}
	if opts.here {
		message += " in the current Compose project"
	}
	switch action {
	case "cd":
		message += " with an existing local Compose project directory"
	case dockerOpen, dockerCopy:
		message += " with a published TCP port accessible on localhost"
	}
	return errors.New(message)
}

func localDocker(target string) bool {
	_, host, _ := strings.Cut(target, " ")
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

func (c *dockerContainer) supports(action, query string, local bool) bool {
	switch action {
	case "cd":
		return local && filepath.IsAbs(c.directory) && directory(c.directory)
	case dockerOpen, dockerCopy:
		return local && len(c.localPorts(query)) > 0
	}
	return true
}
