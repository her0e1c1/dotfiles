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
The current pane is omitted. Enter jumps to the selection, Ctrl-P toggles
a preview of its screen and Ctrl-Y copies its directory without moving.`,
		RunE: func(cmd *cobra.Command, words []string) error {
			return jumpToPane(cmd.Context(), here, words)
		},
	}
	jump.Flags().BoolVar(&here, "here", false, "Limit results to the current Git repository and its worktrees")
	parent := &cobra.Command{
		Use:     "tmux",
		Aliases: []string{"t"},
		Short:   "Find a running pane or start a session for a Git worktree",
		Long: `Without an action, pick a pane as in my tmux go.
Use go to search running panes or start to open a worktree session.`,
		Example: `  my t
  my t go claude
  my t go --here
  my t start .
  my t start login`,
		Args: cobra.NoArgs,
		RunE: jump.RunE,
	}
	parent.AddCommand(jump, tmuxStartCommand(), &cobra.Command{
		Use:   listAction,
		Short: "List all panes, including the current one, with their Git branches and directories",
		Args:  cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error {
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
	})
	return parent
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
