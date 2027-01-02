package tmux

import (
	"errors"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/spf13/cobra"
)

type commands struct{ pick fzf.Picker }

func (c commands) goCommand() *cobra.Command {
	var scope scopeFilter
	var worktree, panes bool
	jump := &cobra.Command{
		Use:   "go [flags] [--] [query]",
		Short: "Jump to another session or search individual panes with --panes",
		Long: `Pick another session, most recently active first. With no query,
go straight to a sole match. Never create a session or worktree.
Use --worktree to include linked worktree sessions.
With --panes, search panes in all worktrees by repository, branch, command,
session, window or directory. Pane paths are relative to each Git worktree
and absolute outside Git. Both modes accept --here or --elsewhere.
Ctrl-V previews the screen. Ctrl-Y copies the absolute path without moving.
Without --panes, Ctrl-X asks once, then closes the highlighted detached session,
stopping its processes and removing it from the restore list.`,
		RunE: func(cmd *cobra.Command, words []string) error {
			if panes {
				return c.jumpToPane(cmd.Context(), scope, words)
			}
			return c.jumpToSession(cmd.Context(), scope, worktree, words)
		},
	}
	jump.Flags().BoolVar(&scope.here, "here", false, "Limit results to the current Git repository")
	jump.Flags().BoolVarP(&scope.elsewhere, "elsewhere", "e", false, "Limit results to other Git repositories")
	jump.MarkFlagsMutuallyExclusive("here", "elsewhere")
	jump.Flags().BoolVarP(&worktree, "worktree", "w", false, "Include sessions for linked Git worktrees")
	jump.Flags().BoolVarP(&panes, "panes", "p", false, "Pick a pane, including panes in linked worktrees")
	return jump
}

func Command(pick fzf.Picker) *cobra.Command {
	c := commands{pick: pick}
	jump := c.goCommand()
	parent := &cobra.Command{
		Use:     "tmux [flags] [--] [branch]",
		Aliases: []string{"t"},
		Short:   "Switch sessions and open Git worktrees in tmux",
		Long: `With no arguments, try my tmux go. If no other session is available,
open this worktree or pick another visited repository.
Pass . or a branch to enter its session, creating it if needed.
Use -- before a branch named like a subcommand.
Navigation flags search running sessions only. Use --worktree to include
linked worktrees. Use my tmux new to create without switching and my tmux restore
to reopen saved sessions.
Use --panes to search by window name, command or worktree-relative path.
Rm closes selected detached sessions and forgets them. Purge closes all
sessions, including the current one and linked worktree sessions, and
keeps the restore list.`,
		Example: `  my tmux
  my tmux go login
  my tmux --here --worktree
  my tmux --elsewhere
  my tmux go --elsewhere --worktree
  my tmux go --panes claude
  my tmux list
  my tmux list --panes
  my tmux .
  my tmux feat/login
  my tmux new
  my tmux new --elsewhere
  my tmux new .
  my tmux new feat/login
  my tmux save
  my tmux restore
  my tmux rm
  my tmux purge`,
		Args: func(cmd *cobra.Command, args []string) error {
			if len(args) > 0 && cmd.Flags().NFlag() != 0 {
				return errors.New("navigation flags cannot be used with a branch or .")
			}
			return cobra.MaximumNArgs(1)(cmd, args)
		},
		RunE: func(cmd *cobra.Command, args []string) error {
			if len(args) > 0 {
				return c.worktreeSession(cmd.Context(), args[0], createAndEnter)
			}
			err := jump.RunE(cmd, args)
			if errors.Is(err, errNoSessions) && cmd.Flags().NFlag() == 0 {
				return c.openUnusedSession(cmd.Context())
			}
			return err
		},
	}
	parent.Flags().AddFlagSet(jump.Flags())
	parent.AddCommand(jump, listCommand(), c.newCommand(), c.removeCommand(),
		purgeCommand(), restoreCommand(), saveCommand())
	return parent
}

func listCommand() *cobra.Command {
	var showPanes bool
	command := &cobra.Command{
		Use:   cli.ListAction,
		Short: "List sessions or show each pane with --panes",
		Long: `Show each session's attachment status, window count, last activity and
commands running in its panes. An asterisk marks the current session.
Use --panes to see every pane, including the current one, with its Git branch and directory.
DIR is relative to each pane's worktree (. at its root) and absolute outside Git.`,
		Args: cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error {
			if !showPanes {
				_, _, err := listSessions(cmd.Context(), cmd.OutOrStdout())
				return err
			}
			return listPanes(cmd.Context(), cmd.OutOrStdout())
		},
	}
	command.Flags().BoolVarP(&showPanes, "panes", "p", false, "List individual panes instead of sessions")
	return command
}
