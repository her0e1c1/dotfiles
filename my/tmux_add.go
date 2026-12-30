package main

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"slices"
	"strings"
	"unicode"

	"github.com/spf13/cobra"
)

func tmuxAddCommand() *cobra.Command {
	var elsewhere bool
	command := &cobra.Command{
		Use:   "add [flags] [--] [branch]",
		Short: "Open a session for a branch or another repository",
		Long: `Inside Git, pick a local or remote-tracking branch in fzf. The picker
skips branches whose worktrees already have sessions. Ctrl-V previews
commits. Ctrl-Y copies the branch.

Pass a branch name directly to reuse its session or start one.
Use local branches first, then origin or a unique matching remote. Give
remote/branch to choose a remote explicitly. Run git fetch to refresh refs.
Reuse an existing worktree wherever it lives. Otherwise create one under
.worktrees/<branch>, starting unknown branches at the current HEAD.
Use . to open or resume this worktree, including a detached checkout.

Use -e or --elsewhere without a branch to pick another visited repository
whose main worktree has no session. Outside Git, add does this by default.
The main session uses the repository name. Other sessions use repo@branch.
The worktree path identifies the session even after a rename or cd.`,
		Example: "  my t add\n  my t add -e\n  my t add .\n  my t add feat/login",
		Args: func(cmd *cobra.Command, args []string) error {
			if elsewhere && len(args) != 0 {
				return errors.New("--elsewhere cannot be used with a branch or .")
			}
			return cobra.MaximumNArgs(1)(cmd, args)
		},
		RunE: func(cmd *cobra.Command, args []string) error {
			ctx := cmd.Context()
			if elsewhere {
				return pickRepositorySession(ctx, checkoutAt(ctx, ".").root)
			}
			var branch string
			if len(args) == 1 {
				branch = args[0]
			}
			return addWorktreeSession(ctx, branch, false)
		},
	}
	command.Flags().BoolVarP(&elsewhere, "elsewhere", "e", false, "Open the main worktree of another visited repository")
	return command
}

func addWorktreeSession(ctx context.Context, branch string, initial bool) error {
	root, err := quietOutput(ctx, "git", "rev-parse", "--show-toplevel")
	if err != nil {
		if branch != "" {
			return errors.New("my tmux add: run inside a Git worktree to use a branch or .")
		}
		return pickRepositorySession(ctx, "")
	}
	if !initial && branch != "." {
		return openBranchSession(ctx, branch)
	}
	trees, err := readWorktrees(ctx)
	if err != nil {
		return err
	}
	for _, tree := range trees {
		if tree.path == root {
			return goProject{main: trees[0].path, branch: tree.branch}.openSession(ctx, root)
		}
	}
	return errors.New("my tmux: current worktree is unavailable")
}

func worktreesWithSessions(ctx context.Context) (map[string]bool, error) {
	sessions, err := readTmuxSessions(ctx)
	if err != nil {
		return nil, err
	}
	occupied := make(map[string]bool, len(sessions))
	for i := range sessions {
		if path := sessions[i].path; path != "" {
			occupied[path] = true
		}
	}
	return occupied, nil
}

func (p *goProjects) otherMainWorktrees(currentRoot string) []string {
	currentMain := p.byPath[currentRoot].main
	var repos []string
	for _, path := range p.paths {
		main := p.byPath[path].main
		if _, available := p.byPath[main]; available && main != currentMain {
			repos = append(repos, main)
		}
	}
	return unique(repos)
}

func pickRepositorySession(ctx context.Context, currentRoot string) error {
	dirs, err := existingPaths(directoryHistoryPath(), true)
	if err != nil {
		return err
	}
	projects, err := projectsForPaths(ctx, dirs, gitCheckout{})
	if err != nil {
		return err
	}
	repos := projects.otherMainWorktrees(currentRoot)
	if len(repos) == 0 {
		if currentRoot == "" {
			return errNoHistory
		}
		return errors.New("my tmux add: no other visited repositories with a main worktree. Try my t add . in another repo")
	}
	occupied, err := worktreesWithSessions(ctx)
	if err != nil {
		return err
	}
	repos = slices.DeleteFunc(repos, func(main string) bool { return occupied[main] })
	if len(repos) == 0 {
		return errors.New("my tmux add: all matching main worktrees have sessions. Use my t go to switch")
	}
	path, err := pickPath(ctx, repos, "Repository", nil, "--no-multi")
	if err != nil {
		return err
	}
	return projects.byPath[path].openSession(ctx, path)
}

func (p goProject) openSession(ctx context.Context, path string) error {
	id, err := p.ensureSession(ctx, path)
	if err != nil {
		return err
	}
	return enterWorktreeSession(ctx, id, path)
}

func (p goProject) ensureSession(ctx context.Context, path string) (string, error) {
	sessions, err := readTmuxSessions(ctx)
	if err != nil {
		return "", err
	}
	names := make(map[string]bool, len(sessions))
	for i := range sessions {
		if sessions[i].path == path {
			return sessions[i].id, nil
		}
		names[sessions[i].name] = true
	}
	name := p.sessionName(path, names)
	dir := strings.ReplaceAll(path, "#", "##") + "/."
	if prefix, ok := strings.CutSuffix(path, ";"); ok {
		path = prefix + `\;`
	}
	return output(ctx, "tmux", "new-session", "-dP", "-F", "#{session_id}", "-s", name, "-c", dir,
		";", "set-option", "-t", "="+name+":", "@my_worktree", path)
}

func sessionLabel(label string) string {
	parts := strings.FieldsFunc(label, func(r rune) bool {
		return !unicode.IsLetter(r) && !unicode.IsDigit(r) && r != '_' && r != '/'
	})
	return cmp.Or(strings.Join(parts, "-"), "worktree")
}

func (p goProject) sessionName(path string, names map[string]bool) string {
	base := sessionLabel(filepath.Base(p.main))
	if path != p.main {
		label := cmp.Or(p.branch, filepath.Base(path))
		if p.branch == "" && label == filepath.Base(p.main) {
			label = filepath.Base(filepath.Dir(path))
		}
		base += "@" + sessionLabel(label)
	}
	name := base
	for i := 2; names[name]; i++ {
		name = fmt.Sprintf("%s-%d", base, i)
	}
	return name
}
