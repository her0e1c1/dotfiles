package tmux

import (
	"cmp"
	"context"
	"fmt"
	"maps"
	"os"
	"slices"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/filesystem"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/tmux"
	"github.com/spf13/cobra"
)

func restoreCommand() *cobra.Command {
	return &cobra.Command{
		Use:   "restore",
		Short: "Reopen saved sessions and enter the most recently used one",
		Long: `Reopen the sessions saved in ~/.config/my/session.toml by my tmux save,
new and go, with their windows, pane layouts and pane directories. Reuse
running sessions and skip sessions whose directory is missing. A missing
pane directory opens in the session's directory. Every pane starts a fresh
shell, because running programs are not saved.
Use my tmux rm to close a session and remove it from the saved list.
Closing it directly in tmux keeps it available for restore.`,
		Args: cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error {
			return restoreSessions(cmd.Context())
		},
	}
}

func enterWorktreeSession(ctx context.Context, id string) error {
	if err := saveSessions(ctx, id); err != nil {
		process.Report(fmt.Errorf("my tmux: could not save sessions for restore: %w", err))
	}
	return tmux.Enter(ctx, id)
}

type openSessions struct {
	names, worktrees map[string]string
}

func readOpenSessions(ctx context.Context) (openSessions, error) {
	open := openSessions{names: make(map[string]string), worktrees: make(map[string]string)}
	sessions, err := readSessions(ctx)
	for i := range sessions {
		s := &sessions[i]
		open.names[s.name] = s.id
		if s.path != "" {
			open.worktrees[s.path] = s.id
		}
	}
	return open, err
}

func (o openSessions) reopen(ctx context.Context, name string, s *tmux.Session) (string, error) {
	id := o.names[name]
	if s.Worktree {
		id = o.worktrees[s.Path]
	}
	if id != "" || !filesystem.Directory(s.Path) {
		return id, nil
	}
	taken := make(map[string]bool, len(o.names))
	for existing := range o.names {
		taken[existing] = true
	}
	unique := uniqueName(name, taken)
	id, err := tmux.CreateSession(ctx, unique, s)
	if err != nil {
		return "", fmt.Errorf("restore %q: %w", name, err)
	}
	o.names[unique] = id
	return id, nil
}

func (saved savedSessions) recentNames() []string {
	return slices.SortedStableFunc(slices.Values(slices.Sorted(maps.Keys(saved))), func(a, b string) int {
		return cmp.Compare(saved[b].Used, saved[a].Used)
	})
}

func restoreSessions(ctx context.Context) error {
	saved, _, err := readSaved(savedPath())
	if err != nil {
		return err
	}
	open, err := readOpenSessions(ctx)
	if err != nil {
		return err
	}
	var target string
	for _, name := range saved.recentNames() {
		s := saved[name]
		id, openErr := open.reopen(ctx, name, &s)
		if openErr != nil {
			return openErr
		}
		target = cmp.Or(target, id)
	}
	if target == "" {
		_, err = fmt.Fprintln(os.Stderr, "No saved sessions to restore. Use my tmux new to create one.")
		return err
	}
	return tmux.Enter(ctx, target)
}
