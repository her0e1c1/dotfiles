package main

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"strings"
	"unicode"

	"github.com/spf13/cobra"
)

func tmuxAddCommand() *cobra.Command {
	return &cobra.Command{
		Use:   "add [--] [query]",
		Short: "Create and enter a session for a Git worktree",
		Long: `Pick a worktree without a session in fzf. The choices include
the current repository and repositories you have visited.
Ctrl-V previews commits and changes. Ctrl-Y copies the path and exits.

Use . to create a session at the current worktree root or resume its session.
Sessions are identified by the worktree path in @my_worktree, even if
you rename the session or change directories in its panes.`,
		Example: "  my t add\n  my t add .\n  my t add feat/login",
		RunE: func(cmd *cobra.Command, words []string) error {
			return addWorktreeSession(cmd.Context(), words)
		},
	}
}

func addWorktreeSession(ctx context.Context, words []string) error {
	here := len(words) == 1 && words[0] == "."
	var dirs []string
	if !here {
		cfg, err := loadSettings()
		if err != nil {
			return err
		}
		dirs, err = existingPaths(cfg.DirectoryHistory, true)
		if err != nil {
			return err
		}
	}
	projects, err := navigationProjects(ctx, dirs, false)
	if err != nil {
		return err
	}
	path := projects.current
	if !here {
		action, dir, pickErr := projects.pickWorktreeForSession(ctx, words)
		if pickErr != nil {
			return pickErr
		}
		if action == copyKey {
			return copyToClipboard(ctx, strings.NewReader(dir))
		}
		path = dir
	}
	project, ok := projects.byPath[path]
	if !ok {
		return errors.New("my tmux add .: run inside a Git worktree")
	}
	return project.openSession(ctx, path)
}

func (p *goProjects) pickWorktreeForSession(ctx context.Context, words []string) (string, string, error) {
	sessions, err := readTmuxSessions(ctx)
	if err != nil {
		return "", "", err
	}
	occupied := make(map[string]bool, len(sessions))
	for i := range sessions {
		occupied[sessions[i].path] = true
	}
	var rows []string
	for _, path := range p.paths {
		label := p.label(path)
		if label == "" || occupied[path] {
			continue
		}
		project := tmuxDisplay(filepath.Base(p.byPath[path].main))
		rows = append(rows, fmt.Sprintf("%-16s %s\t%s", project, label, path))
	}
	if len(rows) == 0 {
		return "", "", errors.New("my tmux add: no available Git worktrees. Use my t to find an existing session")
	}
	return chooseDestination(ctx, rows, words, "add")
}

func (p goProject) openSession(ctx context.Context, path string) error {
	sessions, err := readTmuxSessions(ctx)
	if err != nil {
		return err
	}
	names := make(map[string]bool, len(sessions))
	for i := range sessions {
		if sessions[i].path == path {
			return enterTmux(ctx, sessions[i].id)
		}
		names[sessions[i].name] = true
	}
	name := p.sessionName(path, names)
	dir := strings.ReplaceAll(path, "#", "##") + "/."
	if prefix, ok := strings.CutSuffix(path, ";"); ok {
		path = prefix + `\;`
	}
	id, err := output(ctx, "tmux", "new-session", "-dP", "-F", "#{session_id}", "-s", name, "-c", dir,
		";", "set-option", "-t", "="+name+":", "@my_worktree", path)
	if err != nil {
		return err
	}
	return enterTmux(ctx, id)
}

func (p goProject) sessionName(path string, names map[string]bool) string {
	parts := strings.FieldsFunc(filepath.Base(p.main)+"-"+cmp.Or(p.branch, filepath.Base(path)), func(r rune) bool {
		return !unicode.IsLetter(r) && !unicode.IsDigit(r) && r != '_'
	})
	base := cmp.Or(strings.Join(parts, "-"), "worktree")
	name := base
	for i := 2; names[name]; i++ {
		name = fmt.Sprintf("%s-%d", base, i)
	}
	return name
}
