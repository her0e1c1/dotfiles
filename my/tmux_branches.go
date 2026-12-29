package main

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"os"
	"slices"
	"strings"
)

func openBranchSession(ctx context.Context, name string) error {
	branch, err := selectTmuxBranch(ctx, name)
	if err != nil || branch.name == "" {
		return err
	}
	trees, err := readWorktrees(ctx)
	if err != nil {
		return err
	}
	path, err := branch.checkoutPath(ctx, trees)
	if err != nil {
		return err
	}
	return goProject{main: trees[0].path, branch: branch.name}.openSession(ctx, path)
}

func (b gitBranch) checkUpstream(ctx context.Context) error {
	if b.remote == "" || !hasRef(ctx, b.localRef()) {
		return nil
	}
	upstream, err := output(ctx, "git", "for-each-ref", "--format=%(upstream)", b.localRef())
	if err != nil {
		return err
	}
	if upstream != b.ref() {
		return fmt.Errorf("my tmux add: local %q does not track %s/%s", b.name, b.remote, b.name)
	}
	return nil
}

func (b gitBranch) checkoutPath(ctx context.Context, trees []worktree) (string, error) {
	if err := b.checkUpstream(ctx); err != nil {
		return "", err
	}
	for _, tree := range trees {
		if tree.branch == b.name {
			if tree.unavailable || !directory(tree.path) {
				return "", fmt.Errorf("my tmux add: unavailable worktree %q", tree.path)
			}
			return tree.path, nil
		}
	}
	if err := validateWorktreeBranch(ctx, b.name); err != nil {
		return "", err
	}
	dir, err := worktreePath(trees[0].path, b.name)
	if err != nil {
		return "", err
	}
	if _, statErr := os.Lstat(dir); !os.IsNotExist(statErr) {
		return "", fmt.Errorf("my tmux add: worktree path unavailable or already in use: %s", dir)
	}
	return b.createWorktree(ctx, dir, "", false)
}

func selectTmuxBranch(ctx context.Context, name string) (gitBranch, error) {
	const format = "%(refname)%09%(symref)"
	refs, err := output(ctx, "git", "for-each-ref", "--sort=-committerdate", "--format="+format,
		"refs/heads", "refs/remotes")
	if err != nil {
		return gitBranch{}, err
	}
	branches := parseTmuxBranches(refs)
	if name == "" {
		return pickTmuxBranch(ctx, branches)
	}
	return resolveTmuxBranch(branches, name)
}

func parseTmuxBranches(refs string) []gitBranch {
	var branches []gitBranch
	for line := range strings.SplitSeq(refs, "\n") {
		ref, target, _ := strings.Cut(line, "\t")
		if target != "" {
			continue
		}
		if name, ok := strings.CutPrefix(ref, "refs/heads/"); ok {
			branches = append(branches, gitBranch{name: name, remote: ""})
		}
		if tracked, ok := strings.CutPrefix(ref, "refs/remotes/"); ok {
			remote, name, _ := strings.Cut(tracked, "/")
			if name != "" && tracked != remote+"/HEAD" {
				branches = append(branches, gitBranch{name: name, remote: remote})
			}
		}
	}
	return branches
}

func resolveTmuxBranch(branches []gitBranch, name string) (gitBranch, error) {
	local := gitBranch{name: name, remote: ""}
	if slices.Contains(branches, local) {
		return local, nil
	}
	remote, short, _ := strings.Cut(name, "/")
	explicit := gitBranch{name: short, remote: remote}
	if remote != "" && slices.Contains(branches, explicit) {
		return explicit, nil
	}
	var matches []gitBranch
	for _, branch := range branches {
		if branch.name == name {
			if branch.remote == "origin" {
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
		return gitBranch{}, fmt.Errorf("my tmux add: multiple remotes have %q. Use my t add to pick one", name)
	}
}

func tmuxBranchChoices(branches []gitBranch, trees []worktree, occupied map[string]bool) []gitBranch {
	open := make(map[string]bool)
	for _, tree := range trees {
		if occupied[tree.path] {
			open[tree.branch] = true
		}
	}
	local := make(map[string]bool)
	for _, branch := range branches {
		if branch.remote == "" {
			local[branch.name] = true
		}
	}
	var choices []gitBranch
	for _, b := range branches {
		if !open[b.name] && (b.remote == "" || !local[b.name]) {
			choices = append(choices, b)
		}
	}
	return choices
}

func tmuxBranchRows(branches []gitBranch) []string {
	rows := make([]string, len(branches))
	for i, b := range branches {
		rows[i] = b.ref() + "\t[" + cmp.Or(b.remote, "local") + "]\t" + b.name
	}
	return rows
}

func availableTmuxBranches(ctx context.Context, branches []gitBranch) ([]gitBranch, error) {
	if len(branches) == 0 {
		return nil, errors.New("my tmux add: no branches found. Use my t add . for this worktree")
	}
	occupied, err := worktreesWithSessions(ctx)
	if err != nil {
		return nil, err
	}
	var trees []worktree
	if len(occupied) > 0 {
		trees, err = readWorktrees(ctx)
		if err != nil {
			return nil, err
		}
	}
	choices := tmuxBranchChoices(branches, trees, occupied)
	if len(choices) == 0 {
		return nil, errors.New("my tmux add: all branches have sessions. Use my t go to switch")
	}
	return choices, nil
}

func pickTmuxBranch(ctx context.Context, branches []gitBranch) (gitBranch, error) {
	choices, err := availableTmuxBranches(ctx, branches)
	if err != nil {
		return gitBranch{}, err
	}
	index, copyRequested, err := pickNavigation(ctx, tmuxBranchRows(choices), "Branch",
		"--with-nth=2..", "--header", "Enter: open   Ctrl-V: preview   Ctrl-Y: copy branch",
		"--preview", "git log -10 --oneline {1} --", "--preview-window", "down,40%,hidden,wrap")
	if err != nil {
		return gitBranch{}, err
	}
	branch := choices[index]
	if copyRequested {
		return gitBranch{}, copyToClipboard(ctx, strings.NewReader(branch.name))
	}
	if !hasRef(ctx, branch.ref()) {
		return gitBranch{}, fmt.Errorf("my tmux add: branch %q no longer exists", branch.name)
	}
	return branch, nil
}
