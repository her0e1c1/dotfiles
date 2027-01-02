package tmux

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
	"github.com/her0e1c1/dotfiles/my/internal/command/worktree"
)

func (c commands) branchSession(ctx context.Context, name string, mode sessionMode) error {
	branch, err := c.selectBranch(ctx, name, mode)
	if err != nil || branch.Name == "" {
		return err
	}
	trees, err := git.ReadWorktrees(ctx)
	if err != nil {
		return err
	}
	path, err := worktree.CheckoutPath(ctx, branch, trees)
	if _, ok := errors.AsType[worktree.CheckoutConflictError](err); ok {
		return fmt.Errorf("my tmux: %w", err)
	}
	if err != nil {
		return err
	}
	return mode.open(ctx, git.Project{Main: trees[0].Path, Branch: branch.Name}, path)
}

func (c commands) selectBranch(ctx context.Context, name string, mode sessionMode) (git.Branch, error) {
	branches, err := git.Branches(ctx)
	if err != nil {
		return git.Branch{}, err
	}
	if name == "" {
		return c.pickBranch(ctx, branches, mode)
	}
	return resolveBranch(branches, name)
}

func resolveBranch(branches []git.Branch, name string) (git.Branch, error) {
	local := git.Branch{Name: name, Remote: ""}
	if slices.Contains(branches, local) {
		return local, nil
	}
	remote, short, _ := strings.Cut(name, "/")
	explicit := git.Branch{Name: short, Remote: remote}
	if remote != "" && slices.Contains(branches, explicit) {
		return explicit, nil
	}
	var matches []git.Branch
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
		return git.Branch{}, fmt.Errorf("my tmux: multiple remotes have %q. Use my tmux new to pick one", name)
	}
}

func branchChoices(branches []git.Branch, trees []git.Worktree, occupied map[string]bool) []git.Branch {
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
	var choices []git.Branch
	for _, b := range branches {
		if !open[b.Name] && (b.Remote == "" || !local[b.Name]) {
			choices = append(choices, b)
		}
	}
	return choices
}

func branchRows(branches []git.Branch) []string {
	rows := make([]string, len(branches))
	for i, b := range branches {
		rows[i] = b.Ref() + "\t[" + cmp.Or(b.Remote, "local") + "]\t" + b.Name
	}
	return rows
}

func availableBranches(ctx context.Context, branches []git.Branch, mode sessionMode) ([]git.Branch, error) {
	if len(branches) == 0 {
		return nil, errors.New("my tmux new: no branches found. Use my tmux new . for this worktree")
	}
	if mode == reuseAll {
		return branchChoices(branches, nil, nil), nil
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
		return nil, errors.New("my tmux new: all branches have sessions. Use my tmux go to switch")
	}
	return choices, nil
}

func (c commands) pickBranch(ctx context.Context, branches []git.Branch, mode sessionMode) (git.Branch, error) {
	choices, err := availableBranches(ctx, branches, mode)
	if err != nil {
		return git.Branch{}, err
	}
	menu := fzf.Records("Branch", "open")
	menu.Preview = fzf.WithID(git.CommitLogPreview(fzf.ID))
	menu.Copy = "branch"
	result, err := c.pick.Choose(ctx, branchRows(choices), menu)
	if err != nil {
		return git.Branch{}, err
	}
	branch := choices[result.Indices[0]]
	if result.Key == fzf.CopyKey {
		return git.Branch{}, desktop.Copy(ctx, strings.NewReader(branch.Name))
	}
	if !git.HasRef(ctx, branch.Ref()) {
		return git.Branch{}, fmt.Errorf("my tmux new: branch %q no longer exists", branch.Name)
	}
	return branch, nil
}
