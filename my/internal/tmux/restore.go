package tmux

import (
	"context"
	"fmt"
	"os"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

func restoreCommand() *cobra.Command {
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
			return restoreSessions(cmd.Context())
		},
	}
}

func sessionPath() string {
	return fsutil.InHome(".config/my/session")
}

func enterWorktreeSession(ctx context.Context, id, path string) error {
	if path != "" && !strings.Contains(path, "\n") {
		if err := history.RecordPath(sessionPath(), path); err != nil {
			process.Report(fmt.Errorf("my tmux: could not save worktree for restore: %w", err))
		}
	}
	return enter(ctx, id)
}

func restoreSessions(ctx context.Context) error {
	paths, err := history.ExistingDirectories(sessionPath())
	if err != nil {
		return err
	}
	projects, err := git.ProjectsForPaths(ctx, paths, git.Checkout{})
	if err != nil {
		return err
	}
	var target string
	for _, path := range paths {
		project, ok := projects.ByPath[path]
		if !ok {
			continue
		}
		id, openErr := ensureSession(ctx, project, path)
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
	return enter(ctx, target)
}
