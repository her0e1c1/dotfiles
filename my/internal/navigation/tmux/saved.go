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
	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

type savedWindow struct {
	Name   string   `toml:"name,omitempty"`
	Layout string   `toml:"layout,omitempty"`
	Panes  []string `toml:"panes"`
}

type savedSession struct {
	Path     string        `toml:"path"`
	Worktree bool          `toml:"worktree,omitempty"`
	ID       string        `toml:"id"`
	Used     int64         `toml:"used"`
	Windows  []savedWindow `toml:"windows"`
}

type savedSessions map[string]savedSession

const savedFormat = "#{session_id}\t#{pid}\t#{" + escapes + "session_name}\t#{" + escapes + "@my_worktree}\t" +
	"#{" + escapes + "session_path}\t#{session_last_attached}\t#{window_id}\t#{automatic-rename}\t" +
	"#{" + escapes + "window_name}\t#{" + escapes + "window_layout}\t#{" + escapes + "pane_current_path}"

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
	path := fsutil.InHome(".config/my/session.toml")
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
	return fsutil.WithLock(path, func() error {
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
		return fsutil.ReplaceFile(path, updated.String(), nil, 0o600)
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
	maps.DeleteFunc(saved, func(_ string, old savedSession) bool {
		return ids[old.ID] || old.Worktree && worktrees[old.Path]
	})
	maps.Copy(saved, running)
}

func (saved savedSessions) lastUsed(name string, s *savedSession) int64 {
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
	f, err := splitFields(line, fieldCount)
	if err != nil {
		return savedRow{}, err
	}
	return savedRow{
		id: f[0], server: f[1], name: f[2], worktree: f[3], sessionPath: f[4], attached: f[5],
		window: f[6], automatic: f[7], title: f[8], layout: f[9], path: f[10],
	}, nil
}

func (r *savedRow) session(entered string) (savedSession, error) {
	s := savedSession{Path: r.sessionPath, Worktree: false, ID: r.server + ":" + r.id, Used: 0, Windows: nil}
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

func (r *savedRow) savedWindow() savedWindow {
	w := savedWindow{Name: "", Layout: r.layout, Panes: nil}
	if r.automatic == "0" {
		w.Name = r.title
	}
	return w
}

func runningSessions(ctx context.Context, entered string) (savedSessions, error) {
	data, err := paneLines(ctx, savedFormat)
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
	if len(closed) == 0 || !fsutil.RegularFile(savedPath()) {
		return nil
	}
	return editSaved(func(saved savedSessions) error {
		for _, s := range closed {
			maps.DeleteFunc(saved, func(name string, old savedSession) bool {
				return name == s.name || old.ID == s.server+":"+s.id || old.Worktree && old.Path == s.path
			})
		}
		return nil
	})
}

func literal(value string) string {
	return argument(strings.ReplaceAll(value, "#", "##"))
}

func (s *savedSession) directory(path string) string {
	if !fsutil.Directory(path) {
		path = s.Path
	}
	return literal(path)
}

func createSession(ctx context.Context, name string, s *savedSession) (string, error) {
	windows := s.Windows
	if len(windows) == 0 {
		windows = []savedWindow{{Name: "", Layout: "", Panes: nil}}
	}
	args := []string{"new-session", "-dP", "-F", "#{session_id}\t#{window_id}", "-s", literal(name)}
	args = append(args, s.windowArguments(&windows[0])...)
	if s.Worktree {
		args = append(args, ";", "set-option", "-t", "="+name+":", "@my_worktree", argument(s.Path))
	}
	created, err := process.Output(ctx, "tmux", args...)
	if err != nil {
		return "", err
	}
	id, first, _ := strings.Cut(created, "\t")
	for i := range windows {
		window := first
		if i > 0 {
			args := []string{"new-window", "-dP", "-F", "#{window_id}", "-t", id + ":"}
			window, err = process.Output(ctx, "tmux", append(args, s.windowArguments(&windows[i])...)...)
			if err != nil {
				return "", err
			}
		}
		if err := s.splitWindow(ctx, window, &windows[i]); err != nil {
			return "", err
		}
	}
	return id, nil
}

func (s *savedSession) windowArguments(w *savedWindow) []string {
	path := s.Path
	if len(w.Panes) > 0 {
		path = w.Panes[0]
	}
	args := []string{"-c", s.directory(path)}
	if w.Name != "" {
		args = append(args, "-n", literal(w.Name))
	}
	return args
}

func (s *savedSession) splitWindow(ctx context.Context, window string, w *savedWindow) error {
	if len(w.Panes) <= 1 {
		return nil
	}
	for _, path := range w.Panes[1:] {
		if err := process.Run(ctx, "tmux", "split-window", "-t", window, "-c", s.directory(path),
			";", "select-layout", "-t", window, "tiled"); err != nil {
			return err
		}
	}
	if w.Layout != "" {
		if err := process.Run(ctx, "tmux", "select-layout", "-t", window, argument(w.Layout)); err != nil {
			process.Report(fmt.Errorf("my tmux: could not restore a window layout: %w", err))
		}
	}
	return process.Run(ctx, "tmux", "select-pane", "-t", window+".+")
}
