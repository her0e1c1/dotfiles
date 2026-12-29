package main

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"os/exec"
	"path/filepath"
	"strings"
	"unicode"

	"github.com/spf13/cobra"
)

func tmuxStartCommand() *cobra.Command {
	return &cobra.Command{
		Use:   "start [--] [query]",
		Short: "Start or resume a tmux session for a Git worktree",
		Long: `Pick a worktree of the current or a visited repository in fzf.
Active sessions show their window count in parentheses.
Use . to start directly from the root of the current worktree.
Ctrl-V previews commits and changes. Ctrl-Y copies the path and exits.

Sessions are identified by the worktree path in @my_worktree, even if
you rename the session or change directories in its panes.`,
		Example: "  my t start\n  my t start .\n  my t start feat/login",
		RunE: func(cmd *cobra.Command, words []string) error {
			return startWorktreeSession(cmd.Context(), words)
		},
	}
}

func startWorktreeSession(ctx context.Context, words []string) error {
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
		action, dir, pickErr := projects.pickSession(ctx, words)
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
		return errors.New("my tmux start .: run inside a Git worktree")
	}
	return project.openSession(ctx, path)
}

func (p *goProjects) pickSession(ctx context.Context, words []string) (string, string, error) {
	sessions, err := worktreeSessions(ctx)
	if err != nil {
		return "", "", err
	}
	var rows []string
	for _, path := range p.paths {
		label := p.label(path)
		if label == "" {
			continue
		}
		status := "new"
		if session, ok := sessions.byPath[path]; ok {
			status = "active (" + session.windows + ")"
		}
		project := tmuxDisplay(filepath.Base(p.byPath[path].main))
		rows = append(rows, fmt.Sprintf("%-12s %-16s %s\t%s", status, project, label, path))
	}
	if len(rows) == 0 {
		return "", "", errors.New("my tmux start: no Git worktrees found")
	}
	return chooseDestination(ctx, rows, words, "start")
}

type worktreeSession struct {
	id, windows string
}

type tmuxSessions struct {
	names  map[string]bool
	byPath map[string]worktreeSession
}

func worktreeSessions(ctx context.Context) (tmuxSessions, error) {
	const format = "#{session_id}\t#{" + tmuxEscapes + "session_name}\t#{session_windows}\t#{" +
		tmuxEscapes + "@my_worktree}"
	sessions := tmuxSessions{names: make(map[string]bool), byPath: make(map[string]worktreeSession)}
	data, err := quietOutput(ctx, "tmux", "list-sessions", "-F", format)
	if err != nil {
		if exit, ok := errors.AsType[*exec.ExitError](err); ok && exit.ExitCode() == 1 {
			return sessions, nil
		}
		return sessions, err
	}
	for line := range strings.SplitSeq(data, "\n") {
		const sessionFields = 4
		fields, parseErr := tmuxFields(line, sessionFields)
		if parseErr != nil {
			return sessions, parseErr
		}
		sessions.names[fields[1]] = true
		if fields[3] != "" {
			sessions.byPath[fields[3]] = worktreeSession{id: fields[0], windows: fields[2]}
		}
	}
	return sessions, nil
}

func (p goProject) openSession(ctx context.Context, path string) error {
	sessions, err := worktreeSessions(ctx)
	if err != nil {
		return err
	}
	if session, ok := sessions.byPath[path]; ok {
		return enterTmux(ctx, session.id)
	}
	name := p.sessionName(path, sessions.names)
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
