package tmux

import (
	"bytes"
	"context"
	"errors"
	"fmt"
	"maps"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"time"

	"github.com/BurntSushi/toml"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/filesystem"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/tmux"
	"github.com/spf13/cobra"
)

type savedSessions map[string]tmux.Session

func saveCommand() *cobra.Command {
	return &cobra.Command{
		Use:   "save",
		Short: "Save every session's windows and pane directories",
		Long: `Save each session to ~/.config/my/session.toml under its name, with its
directory, window layouts, window names you chose and pane directories.
Sessions that are no longer running stay saved. A renamed session replaces
its old entry. Edit the file to drop a session that is already closed.
The tmux status line of these dotfiles runs this while a client is attached.`,
		Example: "  my tmux save",
		Args:    cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error {
			return saveSessions(cmd.Context(), "")
		},
	}
}

func savedPath() string {
	path := filesystem.InHome(".config/my/session.toml")
	if resolved, err := filepath.EvalSymlinks(path); err == nil {
		return resolved
	}
	return path
}

func readSaved(path string) (savedSessions, []byte, error) {
	data, err := os.ReadFile(filepath.Clean(path))
	if err != nil && !errors.Is(err, os.ErrNotExist) {
		return nil, nil, err
	}
	saved := make(savedSessions)
	if _, err := toml.Decode(string(data), &saved); err != nil {
		return nil, nil, fmt.Errorf("my tmux: %s: %w", path, err)
	}
	return saved, data, nil
}

func editSaved(edit func(savedSessions) error) error {
	path := savedPath()
	if err := os.MkdirAll(filepath.Dir(path), 0o700); err != nil {
		return err
	}
	return filesystem.WithLock(path, func() error {
		saved, data, err := readSaved(path)
		if err != nil {
			return err
		}
		if err := edit(saved); err != nil {
			return err
		}
		var updated bytes.Buffer
		if err := toml.NewEncoder(&updated).Encode(saved); err != nil {
			return err
		}
		if bytes.Equal(updated.Bytes(), data) {
			return nil
		}
		return filesystem.ReplaceFile(path, updated.String(), nil, 0o600)
	})
}

func saveSessions(ctx context.Context, entered string) error {
	return editSaved(func(saved savedSessions) error {
		running, err := runningSessions(ctx, entered)
		if err != nil {
			return err
		}
		merge(saved, running)
		return nil
	})
}

func merge(saved, running savedSessions) {
	ids := make(map[string]bool, len(running))
	worktrees := make(map[string]bool, len(running))
	for name, s := range running {
		ids[s.ID] = true
		if s.Worktree {
			worktrees[s.Path] = true
		}
		s.Used = max(s.Used, saved.lastUsed(name, &s))
		running[name] = s
	}
	maps.DeleteFunc(saved, func(_ string, old tmux.Session) bool {
		return ids[old.ID] || old.Worktree && worktrees[old.Path]
	})
	maps.Copy(saved, running)
}

func (saved savedSessions) lastUsed(name string, s *tmux.Session) int64 {
	used := saved[name].Used
	for _, old := range saved {
		if old.ID == s.ID || s.Worktree && old.Worktree && old.Path == s.Path {
			used = max(used, old.Used)
		}
	}
	return used
}

type savedRow struct {
	id, server, name, worktree, sessionPath, attached, window, automatic, title, layout, path string
}

func parseSavedRow(line string) (savedRow, error) {
	const fieldCount = 11
	f, err := tmux.SplitFields(line, fieldCount)
	if err != nil {
		return savedRow{}, err
	}
	return savedRow{
		id: f[0], server: f[1], name: f[2], worktree: f[3], sessionPath: f[4], attached: f[5],
		window: f[6], automatic: f[7], title: f[8], layout: f[9], path: f[10],
	}, nil
}

func (r *savedRow) session(entered string) (tmux.Session, error) {
	s := tmux.Session{Path: r.sessionPath, Worktree: false, ID: r.server + ":" + r.id, Used: 0, Windows: nil}
	if r.worktree != "" {
		s.Path, s.Worktree = r.worktree, true
	}
	if r.id == entered {
		s.Used = time.Now().Unix()
		return s, nil
	}
	var err error
	if r.attached != "" {
		s.Used, err = strconv.ParseInt(r.attached, 10, 64)
	}
	return s, err
}

func (r *savedRow) savedWindow() tmux.Window {
	w := tmux.Window{Name: "", Layout: r.layout, Panes: nil}
	if r.automatic == "0" {
		w.Name = r.title
	}
	return w
}

func runningSessions(ctx context.Context, entered string) (savedSessions, error) {
	data, err := tmux.SessionPanes(ctx, tmux.SavedFormat)
	if err != nil || data == "" {
		return nil, err
	}
	running := make(savedSessions)
	var lastWindow string
	for line := range strings.SplitSeq(data, "\n") {
		r, err := parseSavedRow(line)
		if err != nil {
			return nil, err
		}
		s, found := running[r.name]
		if !found {
			if s, err = r.session(entered); err != nil {
				return nil, err
			}
		}
		if !found || r.window != lastWindow {
			lastWindow = r.window
			s.Windows = append(s.Windows, r.savedWindow())
		}
		last := &s.Windows[len(s.Windows)-1]
		last.Panes = append(last.Panes, r.path)
		running[r.name] = s
	}
	return running, nil
}

func forgetSessions(closed []*session) error {
	if len(closed) == 0 || !filesystem.RegularFile(savedPath()) {
		return nil
	}
	return editSaved(func(saved savedSessions) error {
		for _, s := range closed {
			maps.DeleteFunc(saved, func(name string, old tmux.Session) bool {
				return name == s.name || old.ID == s.server+":"+s.id || old.Worktree && old.Path == s.path
			})
		}
		return nil
	})
}
