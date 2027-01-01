package tmux

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/her0e1c1/dotfiles/my/internal/worktree"
)

func (c commands) openBranchSession(ctx context.Context, name string) error {
	branch, err := c.selectBranch(ctx, name)
	if err != nil || branch.Name == "" {
		return err
	}
	trees, err := git.ReadWorktrees(ctx)
	if err != nil {
		return err
	}
	path, err := branch.CheckoutPath(ctx, trees)
	if _, ok := errors.AsType[worktree.CheckoutConflictError](err); ok {
		return fmt.Errorf("my tmux add: %w", err)
	}
	if err != nil {
		return err
	}
	return openSession(ctx, git.Project{Main: trees[0].Path, Branch: branch.Name}, path)
}

func (c commands) selectBranch(ctx context.Context, name string) (worktree.Branch, error) {
	const format = "%(refname)%09%(symref)"
	refs, err := process.Output(ctx, "git", "for-each-ref", "--sort=-committerdate", "--format="+format,
		"refs/heads", "refs/remotes")
	if err != nil {
		return worktree.Branch{}, err
	}
	branches := parseBranches(refs)
	if name == "" {
		return c.pickBranch(ctx, branches)
	}
	return resolveBranch(branches, name)
}

func parseBranches(refs string) []worktree.Branch {
	var branches []worktree.Branch
	for line := range strings.SplitSeq(refs, "\n") {
		ref, target, _ := strings.Cut(line, "\t")
		if target != "" {
			continue
		}
		if name, ok := strings.CutPrefix(ref, "refs/heads/"); ok {
			branches = append(branches, worktree.Branch{Name: name, Remote: ""})
		}
		if tracked, ok := strings.CutPrefix(ref, "refs/remotes/"); ok {
			remote, name, _ := strings.Cut(tracked, "/")
			if name != "" && tracked != remote+"/HEAD" {
				branches = append(branches, worktree.Branch{Name: name, Remote: remote})
			}
		}
	}
	return branches
}

func resolveBranch(branches []worktree.Branch, name string) (worktree.Branch, error) {
	local := worktree.Branch{Name: name, Remote: ""}
	if slices.Contains(branches, local) {
		return local, nil
	}
	remote, short, _ := strings.Cut(name, "/")
	explicit := worktree.Branch{Name: short, Remote: remote}
	if remote != "" && slices.Contains(branches, explicit) {
		return explicit, nil
	}
	var matches []worktree.Branch
	for _, branch := range branches {
		if branch.Name == name {
			if branch.Remote == "origin" {
				return branch, nil
			}
			matches = append(matches, branch)
		}
	}
	switch len(matches) {
	case 0:
		return local, nil
	case 1:
		return matches[0], nil
	default:
		return worktree.Branch{}, fmt.Errorf("my tmux add: multiple remotes have %q. Use my t add to pick one", name)
	}
}

func branchChoices(branches []worktree.Branch, trees []git.Worktree, occupied map[string]bool) []worktree.Branch {
	open := make(map[string]bool)
	for _, tree := range trees {
		if occupied[tree.Path] {
			open[tree.Branch] = true
		}
	}
	local := make(map[string]bool)
	for _, branch := range branches {
		if branch.Remote == "" {
			local[branch.Name] = true
		}
	}
	var choices []worktree.Branch
	for _, b := range branches {
		if !open[b.Name] && (b.Remote == "" || !local[b.Name]) {
			choices = append(choices, b)
		}
	}
	return choices
}

func branchRows(branches []worktree.Branch) []string {
	rows := make([]string, len(branches))
	for i, b := range branches {
		rows[i] = b.Ref() + "\t[" + cmp.Or(b.Remote, "local") + "]\t" + b.Name
	}
	return rows
}

func availableBranches(ctx context.Context, branches []worktree.Branch) ([]worktree.Branch, error) {
	if len(branches) == 0 {
		return nil, errors.New("my tmux add: no branches found. Use my t add . for this worktree")
	}
	occupied, err := worktreesWithSessions(ctx)
	if err != nil {
		return nil, err
	}
	var trees []git.Worktree
	if len(occupied) > 0 {
		trees, err = git.ReadWorktrees(ctx)
		if err != nil {
			return nil, err
		}
	}
	choices := branchChoices(branches, trees, occupied)
	if len(choices) == 0 {
		return nil, errors.New("my tmux add: all branches have sessions. Use my t go to switch")
	}
	return choices, nil
}

func (c commands) pickBranch(ctx context.Context, branches []worktree.Branch) (worktree.Branch, error) {
	choices, err := availableBranches(ctx, branches)
	if err != nil {
		return worktree.Branch{}, err
	}
	menu := picker.Records("Branch")
	menu.Preview = picker.WithID("git log -10 --oneline " + picker.ID + " --")
	menu.Keys = []string{picker.CopyKey}
	menu.Header = "Enter: open   Ctrl-V: preview   Ctrl-Y: copy branch"
	selected, key, err := picker.Choose(ctx, c.pick, picker.Rows(branchRows(choices), choices), menu, false)
	if err != nil {
		return worktree.Branch{}, err
	}
	branch := selected[0]
	if key == picker.CopyKey {
		return worktree.Branch{}, shell.Copy(ctx, strings.NewReader(branch.Name))
	}
	if !git.HasRef(ctx, branch.Ref()) {
		return worktree.Branch{}, fmt.Errorf("my tmux add: branch %q no longer exists", branch.Name)
	}
	return branch, nil
}
