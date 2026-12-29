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
	var here, panes bool
	jump := &cobra.Command{
		Use:   "go [flags] [--] [query]",
		Short: "Jump to another session or search individual panes with --panes",
		Long: `Pick another session, most recently active first. With no query,
go straight to a sole match. With --panes, search across all windows
by repository, branch, command, session, window or directory.
Ctrl-V previews the screen. Ctrl-Y copies the directory without moving.`,
		RunE: func(cmd *cobra.Command, words []string) error {
			if panes {
				return jumpToPane(cmd.Context(), here, words)
			}
			return jumpToSession(cmd.Context(), here, words)
		},
	}
	jump.Flags().BoolVar(&here, "here", false, "Limit results to the current Git repository and its worktrees")
	jump.Flags().BoolVar(&panes, "panes", false, "Jump to a pane instead of a session")
	parent := &cobra.Command{
		Use:     "tmux",
		Aliases: []string{"t"},
		Short:   "Switch sessions and open Git worktrees in tmux",
		Long: `Pick a running session as in my tmux go, attaching if outside tmux.
When no sessions exist, open this worktree or pick a visited repository.
Use add to open a branch and restore to reopen saved worktrees.
Rm closes selected detached sessions and forgets them. Purge closes all
sessions, including the current one, and keeps the restore list.`,
		Example: `  my t
  my t go login
  my t go --here
  my t go --panes claude
  my t list
  my t list --panes
  my t add
  my t add .
  my t add feat/login
  my t restore
  my t rm
  my t purge`,
		Args: cobra.NoArgs,
		RunE: jump.RunE,
	}
	parent.Flags().AddFlagSet(jump.Flags())
	parent.AddCommand(jump, tmuxListCommand(), tmuxAddCommand(), tmuxRemoveCommand(),
		tmuxPurgeCommand(), tmuxRestoreCommand())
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
				_, _, err := listTmuxSessions(cmd.Context(), cmd.OutOrStdout())
				return err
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
