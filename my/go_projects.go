package main

import (
	"cmp"
	"context"
	"fmt"
	"strings"
)

type goProjects struct {
	paths        []string
	byPath       map[string]goProject
	currentTrees []worktree
}

type goProject struct {
	main, branch string
}

func projectsForPaths(ctx context.Context, paths []string, current gitCheckout) (goProjects, error) {
	checkouts, err := readCheckouts(ctx, paths)
	if err != nil {
		return goProjects{}, err
	}
	return projectsForCheckouts(ctx, append(checkouts, current), current.commonDir)
}

func projectsForCheckouts(ctx context.Context, checkouts []gitCheckout, currentRepo string) (goProjects, error) {
	var repos []gitCheckout
	var paths []string
	seen := make(map[string]bool)
	for _, checkout := range checkouts {
		if checkout.root == "" {
			continue
		}
		paths = append(paths, checkout.root)
		if !seen[checkout.commonDir] {
			seen[checkout.commonDir] = true
			repos = append(repos, checkout)
		}
	}
	groups, err := readGitInOrder(ctx, repos, func(repo gitCheckout) ([]worktree, error) {
		data, readErr := quietOutput(ctx, "git", "-C", repo.root, "worktree", "list", "--porcelain", "-z")
		if readErr != nil {
			return nil, fmt.Errorf("list worktrees in %q: %w", repo.root, readErr)
		}
		return parseWorktrees(data), nil
	})
	if err != nil {
		return goProjects{}, err
	}
	p := goProjects{paths: paths, byPath: make(map[string]goProject), currentTrees: nil}
	for i, trees := range groups {
		p.add(trees, repos[i].commonDir == currentRepo)
	}
	p.paths = unique(p.paths)
	return p, nil
}

func (p *goProjects) add(trees []worktree, current bool) {
	for _, tree := range trees {
		if tree.unavailable || !directory(tree.path) {
			continue
		}
		if current {
			p.currentTrees = append(p.currentTrees, tree)
		}
		p.paths = append(p.paths, tree.path)
		p.byPath[tree.path] = goProject{main: trees[0].path, branch: tree.branch}
	}
}

func (p *goProjects) label(path string) string {
	project, ok := p.byPath[path]
	if !ok {
		return ""
	}
	kind := "wt"
	if path == project.main {
		kind = "repo"
	}
	return "[" + kind + "] " + cmp.Or(project.branch, "(detached)")
}

func (p *goProjects) rows(ctx context.Context, dirty bool) ([]string, error) {
	rows, err := readGitInOrder(ctx, withoutCurrent(p.paths), func(path string) (string, error) {
		return p.statusRow(ctx, path, dirty), nil
	})
	return unique(rows), err
}

func (p *goProjects) statusRow(ctx context.Context, path string, dirty bool) string {
	label := p.label(path)
	if label == "" {
		return ""
	}
	changes, err := quietOutput(ctx, "git", "--no-optional-locks", "-C", path, "status", "--porcelain",
		"--untracked-files=normal", "--ignore-submodules=none")
	if err != nil || dirty && changes == "" {
		return ""
	}
	status := worktreeClean
	if changes != "" {
		status = fmt.Sprintf("dirty (%d)", strings.Count(changes, "\n")+1)
	}
	return label + "  " + status + "\t" + path
}
