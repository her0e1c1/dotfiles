package tmux

import (
	"context"
	"fmt"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/filesystem"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

type Window struct {
	Name   string   `toml:"name,omitempty"`
	Layout string   `toml:"layout,omitempty"`
	Panes  []string `toml:"panes"`
}

type Session struct {
	Path     string   `toml:"path"`
	Worktree bool     `toml:"worktree,omitempty"`
	ID       string   `toml:"id"`
	Used     int64    `toml:"used"`
	Windows  []Window `toml:"windows"`
}

func literal(value string) string {
	return argument(strings.ReplaceAll(value, "#", "##"))
}

func (s *Session) directory(path string) string {
	if !filesystem.Directory(path) {
		path = s.Path
	}
	return literal(path)
}

func CreateSession(ctx context.Context, name string, s *Session) (string, error) {
	windows := s.Windows
	if len(windows) == 0 {
		windows = []Window{{Name: "", Layout: "", Panes: nil}}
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

func (s *Session) windowArguments(w *Window) []string {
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

func (s *Session) splitWindow(ctx context.Context, window string, w *Window) error {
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

func argument(value string) string {
	if prefix, ok := strings.CutSuffix(value, ";"); ok {
		return prefix + `\;`
	}
	return value
}
