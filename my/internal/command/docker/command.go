package docker

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/docker"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/util/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/util/list"
	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"github.com/spf13/cobra"
)

type actionName string

const (
	chooseAction  actionName = "choose"
	listAction    actionName = cli.ListAction
	logsAction    actionName = "logs"
	shellAction   actionName = "shell"
	cdAction      actionName = "cd"
	openAction    actionName = "open"
	copyAction    actionName = "copy"
	infoAction    actionName = "info"
	execAction    actionName = "exec"
	restartAction actionName = "restart"
	stopAction    actionName = "stop"
	removeAction  actionName = "rm"
)

func (a actionName) needsPort() bool { return a == openAction || a == copyAction }

func (a actionName) needsLocalDocker() bool { return a == cdAction || a.needsPort() }

type actionSpec struct {
	name  actionName
	short string
}

func containerActions() []actionSpec {
	return []actionSpec{
		{logsAction, "Follow logs starting with the last 100 lines"},
		{shellAction, "Start sh in the container (detach with Ctrl-Q, Q)"},
		{cdAction, "Enter the local Compose project directory"},
		{openAction, "Open a local HTTP URL"},
		{copyAction, "Copy a local HTTP URL"},
		{infoAction, "Show the image, uptime, ports, mounts and project"},
		{restartAction, "Restart the container after confirmation"},
		{stopAction, "Stop the container after confirmation"},
	}
}

type options struct {
	sh        shell.Shell
	pick      fzf.Picker
	here, all bool
	since     string
}

func newOptions(pick fzf.Picker, sh shell.Shell) *options {
	opts := new(options)
	opts.pick, opts.sh = pick, sh
	return opts
}

func Command(pick fzf.Picker, sh shell.Shell) *cobra.Command {
	const search = `Search running containers by project, service or container name (case-insensitive).
A number matches an exact published TCP host port. A single match skips
the container picker. Without a query, pick in fzf. The nearest local Compose
directory containing the current directory comes first, marked with *.
Ctrl-V toggles the last 30 log lines. Ctrl-Y copies the container name and exits.`
	opts := newOptions(pick, sh)
	command := &cobra.Command{
		Use:     "docker [--] [query]",
		Aliases: []string{"d"},
		Short:   "Find a container, choose an action or manage Docker resources",
		Long:    search + "\n\nChoose an action after selecting a container, or run a subcommand directly.",
		Example: `  my docker --here
  my docker 3000
  my docker list --all
  my docker logs --all --since 5m shop/api
  my docker exec api -- bin/rails c
  my docker shell db
  my docker cd 3000
  my docker copy frontend
  my docker rm --here`,
		Args: cobra.MaximumNArgs(1),
		RunE: func(cmd *cobra.Command, args []string) error {
			return opts.withChoices(cmd, chooseAction, strings.Join(args, ""), opts.pickAndPerform)
		},
	}
	opts.addHere(command)
	command.AddCommand(opts.containerCommands(search)...)
	command.AddCommand(maintenanceCommands()...)
	return shell.WithDirectoryOutput(command, "cd")
}

func (opts *options) containerCommands(search string) []*cobra.Command {
	var commands []*cobra.Command
	for _, action := range containerActions() {
		sub := opts.subcommand(action.name, action.short, search,
			func(cmd *cobra.Command, target docker.Target, choices []container, query string) error {
				return opts.perform(cmd.Context(), &choices[0], action.name, query, target)
			})
		if action.name == logsAction || action.name == infoAction {
			opts.addAll(sub)
		}
		if action.name == logsAction {
			sub.Flags().StringVar(&opts.since, "since", "", "Show all logs since a timestamp or duration (e.g. 5m)")
			sub.Long = "Show the last 100 lines unless --since is given. Follow only running containers.\n\n" + search
		}
		commands = append(commands, sub)
	}
	listCmd := opts.subcommand(listAction, "Print matching containers without opening fzf", search,
		func(cmd *cobra.Command, _ docker.Target, choices []container, _ string) error {
			return listContainers(cmd, choices)
		})
	listCmd.Long = "List matching containers with the current Compose directory marked by *."
	opts.addAll(listCmd)
	remove := opts.subcommand(removeAction, "Confirm and force-remove containers"+fzf.MultiSelectHelp, search,
		func(cmd *cobra.Command, target docker.Target, choices []container, _ string) error {
			return changeContainers(cmd.Context(), removeAction, target, choices)
		})
	remove.Long = `Use Tab to select multiple running or stopped containers in fzf.
Enter asks for confirmation before force-removing the selected containers.
This discards their writable layers and keeps their volumes.`
	return append(commands, listCmd, opts.execCommand(search), remove)
}

func (opts *options) execCommand(search string) *cobra.Command {
	const short = "Run a command inside a running container"
	exec := &cobra.Command{
		Use:     string(execAction) + " [query] -- COMMAND [ARG ...]",
		Short:   short,
		Long:    short + ".\n\n" + search,
		Example: "  my docker exec api -- bin/rails c\n  my docker exec -- printenv PATH",
		Args:    validateExec,
		RunE: func(cmd *cobra.Command, args []string) error {
			dash := cmd.ArgsLenAtDash()
			return opts.withChoices(cmd, execAction, strings.Join(args[:dash], ""),
				func(cmd *cobra.Command, _ docker.Target, choices []container, _ string) error {
					return docker.Exec(cmd.Context(), choices[0].id, args[dash:])
				})
		},
	}
	opts.addHere(exec)
	return exec
}

type useChoices func(cmd *cobra.Command, target docker.Target, choices []container, query string) error

func (opts *options) subcommand(action actionName, short, search string, use useChoices) *cobra.Command {
	sub := &cobra.Command{
		Use:   string(action) + " [query]",
		Short: short,
		Long:  short + ".\n\n" + search,
		Args:  cobra.MaximumNArgs(1),
		RunE: func(cmd *cobra.Command, args []string) error {
			return opts.withChoices(cmd, action, strings.Join(args, ""), use)
		},
	}
	opts.addHere(sub)
	return sub
}

func (opts *options) addAll(cmd *cobra.Command) {
	cmd.Flags().BoolVar(&opts.all, "all", false, "Include stopped and restarting containers")
}

func (opts *options) addHere(cmd *cobra.Command) {
	cmd.Flags().BoolVar(&opts.here, "here", false, "Limit results to the nearest local Compose project directory")
}

func validateExec(cmd *cobra.Command, args []string) error {
	dash := cmd.ArgsLenAtDash()
	if dash < 0 || dash > 1 || dash == len(args) || args[dash] == "" {
		return errors.New("expected an optional container query followed by -- COMMAND [ARG ...]")
	}
	return nil
}

func (opts *options) withChoices(cmd *cobra.Command, action actionName, query string, use useChoices) error {
	target, err := docker.InspectTarget(cmd.Context())
	if err != nil {
		return err
	}
	choices, err := opts.choices(cmd.Context(), action, query, target.Local())
	if err != nil || len(choices) == 0 {
		return err
	}
	return use(cmd, target, choices, query)
}

func (opts *options) pickAndPerform(cmd *cobra.Command, target docker.Target, choices []container, query string) error {
	ctx := cmd.Context()
	action, err := choices[0].pickAction(ctx, opts.pick, query, target.Local())
	if err != nil {
		return err
	}
	return opts.perform(ctx, &choices[0], action, query, target)
}

func listContainers(cmd *cobra.Command, containers []container) error {
	table, err := newContainerTable(cmd.Context(), containers)
	if err != nil {
		return err
	}
	return list.Write(cmd.OutOrStdout(), table)
}

func (opts *options) choices(ctx context.Context, action actionName, query string, local bool) ([]container, error) {
	if !local && (opts.here || action.needsLocalDocker()) {
		return nil, errors.New("my docker: a local Docker connection is required")
	}
	containers, err := loadContainers(ctx, process.Output, opts.here || opts.includeStopped(action))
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

func locateProjects(containers []container, local bool) error {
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
	markProject(containers, cwd)
	return nil
}

func (opts *options) includeStopped(action actionName) bool {
	return opts.all || action == removeAction
}

func (opts *options) matches(c *container, action actionName, query string, local bool) bool {
	if opts.here && !c.here {
		return false
	}
	if !opts.includeStopped(action) && c.state != docker.Running {
		return false
	}
	return c.matches(query) && c.supports(action, query, local)
}

func (opts *options) selectMatches(
	ctx context.Context, containers []container, action actionName, query string, local bool,
) ([]container, error) {
	if err := locateProjects(containers, local); err != nil {
		return nil, err
	}
	choices := slices.DeleteFunc(containers, func(c container) bool {
		return !opts.matches(&c, action, query, local)
	})
	if len(choices) == 0 {
		return nil, opts.noMatch(action, query)
	}
	if action == listAction || (action != removeAction && query != "" && len(choices) == 1) {
		return choices, nil
	}
	return pickContainers(ctx, opts.pick, choices, action == removeAction)
}

func (opts *options) noMatch(action actionName, query string) error {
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
	if action == cdAction {
		message += " with an existing local Compose project directory"
	}
	if action.needsPort() {
		message += " with a published TCP port accessible on localhost"
	}
	return errors.New(message)
}

func (c *container) supports(action actionName, query string, local bool) bool {
	if action == cdAction {
		return local && filepath.IsAbs(c.directory) && fsutil.Directory(c.directory)
	}
	if action.needsPort() {
		return local && len(c.localPorts(query)) > 0
	}
	return true
}
