package main

import (
	"context"
	"errors"
	"fmt"
	"net/url"
	"os"
	"strconv"
	"strings"

	"github.com/spf13/cobra"
)

func tmuxCommand() *cobra.Command {
	var here bool
	jump := &cobra.Command{
		Use:   "go [--here] [--] [query]",
		Short: "Find another pane and jump to it, attaching if outside tmux",
		Long: `Search by repository, branch, command, session, window or directory.
The current pane is omitted. Enter jumps to the selection, Ctrl-V toggles
a preview of its screen and Ctrl-Y copies its directory without moving.`,
		RunE: func(cmd *cobra.Command, words []string) error {
			return jumpToPane(cmd.Context(), here, words)
		},
	}
	jump.Flags().BoolVar(&here, "here", false, "Limit results to the current Git repository and its worktrees")
	parent := &cobra.Command{
		Use:     "tmux",
		Aliases: []string{"t"},
		Short:   "Jump to a pane and manage tmux sessions",
		Long: `Without an action, pick a pane as in my tmux go.
Use list to see sessions, add to open a Git worktree in a new session,
and rm to close detached sessions after confirmation.`,
		Example: `  my t
  my t go claude
  my t go --here
  my t list
  my t list --panes
  my t add .
  my t add login
  my t rm`,
		Args: cobra.NoArgs,
		RunE: jump.RunE,
	}
	parent.AddCommand(jump, tmuxListCommand(), tmuxAddCommand(), tmuxRemoveCommand())
	return parent
}

func tmuxListCommand() *cobra.Command {
	var showPanes bool
	command := &cobra.Command{
		Use:   listAction,
		Short: "List sessions or show each pane with --panes",
		Long: `Show each session's attachment status, window count, last activity and
commands running in its panes. An asterisk marks the current session.
Use --panes to see every pane, including the current one, with its Git branch and directory.`,
		Args: cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error {
			if !showPanes {
				return listTmuxSessions(cmd.Context(), cmd.OutOrStdout())
			}
			panes, err := tmuxPanes(cmd.Context(), "", false)
			if err != nil {
				return err
			}
			for i := range panes {
				if _, err := fmt.Fprintln(cmd.OutOrStdout(), panes[i].row()); err != nil {
					return err
				}
			}
			return nil
		},
	}
	command.Flags().BoolVar(&showPanes, "panes", false, "List individual panes instead of sessions")
	return command
}

func enterTmux(ctx context.Context, target string) error {
	action := "attach-session"
	if os.Getenv("TMUX") != "" {
		action = "switch-client"
	}
	return run(ctx, "tmux", action, "-t", target)
}

const tmuxEscapes = "s|%|%25|;s|\n|%0A|;s|\t|%09|:"

func tmuxFields(line string, count int) ([]string, error) {
	fields := strings.Split(line, "\t")
	if len(fields) != count || fields[0] == "" {
		return nil, errors.New("my tmux: unexpected tmux output")
	}
	for i := 1; i < len(fields); i++ {
		value, err := url.PathUnescape(fields[i])
		if err != nil {
			return nil, err
		}
		fields[i] = value
	}
	return fields, nil
}

func tmuxDisplay(line string) string {
	quoted := strconv.Quote(line)
	return quoted[1 : len(quoted)-1]
}
