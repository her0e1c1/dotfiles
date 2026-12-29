package main

import (
	"context"
	"errors"
	"fmt"
	"os"
	"slices"
	"strings"
)

type tmuxBranch struct {
	name, remote string
}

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

func (b tmuxBranch) checkoutPath(ctx context.Context, trees []worktree) (string, error) {
	if b.remote != "" && hasRef(ctx, "refs/heads/"+b.name) {
		upstream, err := output(ctx, "git", "for-each-ref", "--format=%(upstream)", "refs/heads/"+b.name)
		if err != nil {
			return "", err
		}
		if upstream != "refs/remotes/"+b.remote+"/"+b.name {
			return "", fmt.Errorf("my tmux add: local %q does not track %s/%s", b.name, b.remote, b.name)
		}
	}
	for _, tree := range trees {
		if tree.branch == b.name {
			if tree.unavailable || !directory(tree.path) {
				return "", fmt.Errorf("my tmux add: unavailable worktree %q", tree.path)
			}
			return tree.path, nil
		}
	}
	return b.create(ctx, trees[0].path)
}

func selectTmuxBranch(ctx context.Context, name string) (tmuxBranch, error) {
	const format = "%(refname)%09%(symref)"
	refs, err := output(ctx, "git", "for-each-ref", "--sort=-committerdate", "--format="+format,
		"refs/heads", "refs/remotes")
	if err != nil {
		return tmuxBranch{}, err
	}
	branches := parseTmuxBranches(refs)
	if name == "" {
		return pickTmuxBranch(ctx, branches)
	}
	return resolveTmuxBranch(branches, name)
}

func (b tmuxBranch) create(ctx context.Context, root string) (string, error) {
	if err := validateWorktreeBranch(ctx, b.name); err != nil {
		return "", err
	}
	dir, err := worktreePath(root, b.name)
	if err != nil {
		return "", err
	}
	if _, statErr := os.Lstat(dir); !os.IsNotExist(statErr) {
		return "", fmt.Errorf("my tmux add: worktree path unavailable or already in use: %s", dir)
	}
	return createWorktree(ctx, dir, b.name, b.remote, "", false)
}

func parseTmuxBranches(refs string) []tmuxBranch {
	var branches []tmuxBranch
	for line := range strings.SplitSeq(refs, "\n") {
		ref, target, _ := strings.Cut(line, "\t")
		if target != "" {
			continue
		}
		if name, ok := strings.CutPrefix(ref, "refs/heads/"); ok {
			branches = append(branches, tmuxBranch{name: name, remote: ""})
		}
		if tracked, ok := strings.CutPrefix(ref, "refs/remotes/"); ok {
			remote, name, _ := strings.Cut(tracked, "/")
			if name != "" && tracked != remote+"/HEAD" {
				branches = append(branches, tmuxBranch{name: name, remote: remote})
			}
		}
	}
	return branches
}

func resolveTmuxBranch(branches []tmuxBranch, name string) (tmuxBranch, error) {
	local := tmuxBranch{name: name, remote: ""}
	if slices.Contains(branches, local) {
		return local, nil
	}
	remote, short, _ := strings.Cut(name, "/")
	explicit := tmuxBranch{name: short, remote: remote}
	if remote != "" && slices.Contains(branches, explicit) {
		return explicit, nil
	}
	var matches []tmuxBranch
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
		return tmuxBranch{}, fmt.Errorf("my tmux add: multiple remotes have %q. Use my t add to pick one", name)
	}
}

func tmuxBranchRows(branches []tmuxBranch, trees []worktree, occupied map[string]bool) []string {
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
	var rows []string
	for _, b := range branches {
		if open[b.name] {
			continue
		}
		switch {
		case b.remote == "":
			rows = append(rows, "refs/heads/"+b.name+"\t[local]\t"+b.name)
		case !local[b.name]:
			rows = append(rows, "refs/remotes/"+b.remote+"/"+b.name+"\t["+b.remote+"]\t"+b.name)
		}
	}
	return rows
}

func availableTmuxBranchRows(ctx context.Context, branches []tmuxBranch) ([]string, error) {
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
	rows := tmuxBranchRows(branches, trees, occupied)
	if len(rows) == 0 {
		return nil, errors.New("my tmux add: all branches have sessions. Use my t go to switch")
	}
	return rows, nil
}

func pickTmuxBranch(ctx context.Context, branches []tmuxBranch) (tmuxBranch, error) {
	rows, err := availableTmuxBranchRows(ctx, branches)
	if err != nil {
		return tmuxBranch{}, err
	}
	result, err := fzfOutput(ctx, rows, "\x00", "--read0", "--print0", "--no-multi",
		"--prompt", "Branch > ", "--delimiter", `\t`, "--with-nth=2..",
		"--header", "Enter: open   Ctrl-V: preview   Ctrl-Y: copy branch", "--with-shell", "sh -c",
		"--preview", "git log -10 --oneline {1} --", "--preview-window", "down,40%,hidden,wrap",
		"--bind", previewBinding, "--expect", copyKey)
	if err != nil {
		return tmuxBranch{}, err
	}
	ref, value, err := destination(rows, result)
	if err != nil {
		return tmuxBranch{}, err
	}
	_, name, _ := strings.Cut(value, "\t")
	if ref == copyKey {
		return tmuxBranch{}, copyToClipboard(ctx, strings.NewReader(name))
	}
	if !hasRef(ctx, ref) {
		return tmuxBranch{}, fmt.Errorf("my tmux add: branch %q no longer exists", name)
	}
	var remote string
	if tracked, ok := strings.CutPrefix(ref, "refs/remotes/"); ok {
		remote, _, _ = strings.Cut(tracked, "/")
	}
	return tmuxBranch{name: name, remote: remote}, nil
}
