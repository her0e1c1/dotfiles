package main

import (
	"context"
	"fmt"
	"os"
	"slices"
	"strings"

	"github.com/spf13/cobra"
)

func tmuxRestoreCommand() *cobra.Command {
	return &cobra.Command{
		Use:   "restore",
		Short: "Reopen saved worktrees and enter the most recent one",
		Long: `Reopen the worktrees saved in ~/.config/my/session by my tmux add and go.
Reuse running sessions and skip missing worktrees. Each new session opens
a fresh shell at the worktree root. Programs and pane layouts are not saved.
Use my tmux rm to close a session and remove it from the saved list.
Closing it directly in tmux keeps it available for restore.`,
		Args: cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error {
			return restoreTmuxSessions(cmd.Context())
		},
	}
}

func tmuxSessionPath() string {
	return inHome(".config/my/session")
}

func enterWorktreeSession(ctx context.Context, id, path string) error {
	if path != "" && !strings.Contains(path, "\n") {
		if err := recordPath(tmuxSessionPath(), path); err != nil {
			report(fmt.Errorf("my tmux: could not save worktree for restore: %w", err))
		}
	}
	return enterTmux(ctx, id)
}

func forgetWorktreeSessions(paths []string) error {
	path := tmuxSessionPath()
	if len(paths) == 0 || !regularFile(path) {
		return nil
	}
	return withHistoryLock(path, func() error {
		h, err := readHistory(path, false, false)
		if err != nil {
			return err
		}
		var kept strings.Builder
		for _, entry := range h.entries {
			if !slices.Contains(paths, entry.key) {
				kept.WriteString(entry.raw)
			}
		}
		return replaceFile(h.path, kept.String(), h.data, 0o600)
	})
}

func restoreTmuxSessions(ctx context.Context) error {
	paths, err := existingPaths(tmuxSessionPath(), true)
	if err != nil {
		return err
	}
	roots, err := repositoryRoots(ctx, paths, true)
	if err != nil {
		return err
	}
	projects, err := projectsForRoots(ctx, roots, "")
	if err != nil {
		return err
	}
	var target string
	for _, path := range paths {
		project, ok := projects.byPath[path]
		if !ok {
			continue
		}
		id, openErr := project.ensureSession(ctx, path)
		if openErr != nil {
			return fmt.Errorf("restore %q: %w", path, openErr)
		}
		if target == "" {
			target = id
		}
	}
	if target == "" {
		_, err = fmt.Fprintln(os.Stderr, "No saved worktrees to restore. Use my t add to open one.")
		return err
	}
	return enterTmux(ctx, target)
}
