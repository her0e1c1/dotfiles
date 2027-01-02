package tmux

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"slices"
	"strings"
	"unicode"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/history"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/tmux"
	"github.com/her0e1c1/dotfiles/my/internal/lines"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

func (c commands) newCommand() *cobra.Command {
	var elsewhere, all bool
	command := &cobra.Command{
		Use:   "new [flags] [--] [branch]",
		Short: "Create a session and switch to it",
		Long: `Create a session and switch to it. Outside tmux, attach to it.
Fail if the target worktree already has a session.
Use --all to switch to that session instead.

Inside Git, pick a local or remote-tracking branch in fzf. The picker
skips branches whose worktrees already have sessions unless --all is given.
Ctrl-V previews commits. Ctrl-Y copies the branch.

Pass a branch name directly to skip the picker.
Use local branches first, then origin or a unique matching remote. Give
remote/branch to choose a remote explicitly. Run git fetch to refresh refs.
Reuse an existing worktree wherever it lives. Otherwise create one under
.worktrees/<branch>, starting unknown branches at the current HEAD.
Use . to create a session for this worktree, including a detached checkout.

Use --elsewhere without a branch to pick another visited repository
whose main worktree has no session, or any of them with --all.
Outside Git, new does this by default.
The main session uses the repository name. Other sessions use repo@branch.
The worktree path identifies the session even after a rename or cd.`,
		Example: "  my tmux new\n  my tmux new --all\n  my tmux new --elsewhere\n  my tmux new .\n  my tmux new feat/login",
		Args: func(cmd *cobra.Command, args []string) error {
			if elsewhere && len(args) != 0 {
				return errors.New("--elsewhere cannot be used with a branch or .")
			}
			return cobra.MaximumNArgs(1)(cmd, args)
		},
		RunE: func(cmd *cobra.Command, args []string) error {
			ctx := cmd.Context()
			mode := createNew
			if all {
				mode = reuseAll
			}
			if elsewhere {
				return c.pickRepositorySession(ctx, git.CheckoutAt(ctx, ".").Root, mode)
			}
			var branch string
			if len(args) == 1 {
				branch = args[0]
			}
			return c.worktreeSession(ctx, branch, mode)
		},
	}
	command.Flags().BoolVarP(&elsewhere, "elsewhere", "e", false, "Create a session for another visited repository")
	command.Flags().BoolVar(&all, "all", false, "Include worktrees that have sessions and switch to them")
	return command
}

func (c commands) worktreeSession(ctx context.Context, branch string, mode sessionMode) error {
	root, err := git.QuietRootAt(ctx, ".")
	if err != nil {
		if branch != "" {
			return errors.New("my tmux: run inside a Git worktree to use a branch or .")
		}
		return c.pickRepositorySession(ctx, "", mode)
	}
	if branch != "." {
		return c.branchSession(ctx, branch, mode)
	}
	trees, err := git.ReadWorktrees(ctx)
	if err != nil {
		return err
	}
	for _, tree := range trees {
		if tree.Path == root {
			return mode.open(ctx, git.Project{Main: trees[0].Path, Branch: tree.Branch}, root)
		}
	}
	return errors.New("my tmux: current worktree is unavailable")
}

func worktreesWithSessions(ctx context.Context) (map[string]bool, error) {
	sessions, err := readSessions(ctx)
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

func otherMainWorktrees(p *git.Projects, currentRoot string) []string {
	currentMain := p.ByPath[currentRoot].Main
	var repos []string
	for _, path := range p.Paths {
		main := p.ByPath[path].Main
		if _, available := p.ByPath[main]; available && main != currentMain {
			repos = append(repos, main)
		}
	}
	return lines.Unique(repos)
}

func (c commands) pickRepositorySession(ctx context.Context, currentRoot string, mode sessionMode) error {
	dirs, err := history.Directories()
	if err != nil {
		return err
	}
	projects, err := git.ProjectsForPaths(ctx, dirs, git.Checkout{})
	if err != nil {
		return err
	}
	repos := otherMainWorktrees(&projects, currentRoot)
	if len(repos) == 0 {
		if currentRoot == "" {
			return fzf.ErrNoHistory
		}
		return errors.New("my tmux: no other visited repositories with a main worktree. Try my tmux new . in another repo")
	}
	if mode != reuseAll {
		var occupied map[string]bool
		if occupied, err = worktreesWithSessions(ctx); err != nil {
			return err
		}
		repos = slices.DeleteFunc(repos, func(main string) bool { return occupied[main] })
		if len(repos) == 0 {
			return errors.New("my tmux: all matching main worktrees have sessions. Use my tmux go to switch")
		}
	}
	path, err := c.pick.One(ctx, repos, fzf.Paths("Repository", "open", nil))
	if err != nil {
		return err
	}
	return mode.open(ctx, projects.ByPath[path], path)
}

type sessionMode int

const (
	createNew sessionMode = iota
	createOrReuse
	reuseAll
)

func (mode sessionMode) open(ctx context.Context, p git.Project, path string) error {
	id, err := mode.ensureSession(ctx, p, path)
	if err != nil {
		return err
	}
	return enterWorktreeSession(ctx, id)
}

func (mode sessionMode) ensureSession(ctx context.Context, p git.Project, path string) (string, error) {
	sessions, err := readSessions(ctx)
	if err != nil {
		return "", err
	}
	names := make(map[string]bool, len(sessions))
	for i := range sessions {
		if sessions[i].path == path {
			if mode == createNew {
				return "", fmt.Errorf("my tmux new: session %q already exists for %s", sessions[i].name, path)
			}
			return sessions[i].id, nil
		}
		names[sessions[i].name] = true
	}
	saved, _, err := readSaved(savedPath())
	if err != nil {
		process.Report(err)
	}
	for name, s := range saved {
		if s.Worktree && s.Path == path {
			return tmux.CreateSession(ctx, uniqueName(name, names), &s)
		}
	}
	s := tmux.Session{Path: path, Worktree: true, ID: "", Used: 0, Windows: nil}
	return tmux.CreateSession(ctx, sessionName(p, path, names), &s)
}

func sessionLabel(label string) string {
	parts := strings.FieldsFunc(label, func(r rune) bool {
		return !unicode.IsLetter(r) && !unicode.IsDigit(r) && r != '_' && r != '/'
	})
	return cmp.Or(strings.Join(parts, "-"), "worktree")
}

func sessionName(p git.Project, path string, names map[string]bool) string {
	base := sessionLabel(filepath.Base(p.Main))
	if path != p.Main {
		label := cmp.Or(p.Branch, filepath.Base(path))
		if p.Branch == "" && label == filepath.Base(p.Main) {
			label = filepath.Base(filepath.Dir(path))
		}
		base += "@" + sessionLabel(label)
	}
	return uniqueName(base, names)
}

func uniqueName(base string, names map[string]bool) string {
	name := base
	for i := 2; names[name]; i++ {
		name = fmt.Sprintf("%s-%d", base, i)
	}
	return name
}

func OpenWorktree(ctx context.Context, path string) error {
	sessions, err := WorktreeSessions(ctx)
	if err != nil {
		return err
	}
	if s, ok := sessions[path]; ok {
		return s.Enter(ctx)
	}
	projects, err := git.ProjectsForPaths(ctx, []string{path}, git.Checkout{})
	if err != nil {
		return err
	}
	project, ok := projects.ByPath[path]
	if !ok {
		return errors.New("my tmux: worktree unavailable")
	}
	return createOrReuse.open(ctx, project, path)
}
