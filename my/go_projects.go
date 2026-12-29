package main

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"strings"
)

type goProjects struct {
	current    string
	paths      []string
	byPath     map[string]goProject
	checkedOut map[string]bool
}

type goProject struct {
	main, branch string
}

func navigationProjects(ctx context.Context, dirs []string, here bool) (goProjects, error) {
	current, err := quietOutput(ctx, "git", "rev-parse", "--show-toplevel")
	if err != nil && here {
		return goProjects{}, errors.New("my go --here: run inside a Git worktree")
	}
	visited := make([]string, 0, 1)
	if !here {
		visited, err = repositoryRoots(ctx, dirs, true)
		if err != nil {
			return goProjects{}, err
		}
	}
	return projectsForRoots(ctx, unique(append(visited, current)), current)
}

func projectsForRoots(ctx context.Context, roots []string, current string) (goProjects, error) {
	groups, err := readGitInOrder(ctx, roots, func(root string) ([]worktree, error) {
		data, readErr := quietOutput(ctx, "git", "-C", root, "worktree", "list", "--porcelain", "-z")
		if readErr != nil {
			return nil, fmt.Errorf("list worktrees in %q: %w", root, readErr)
		}
		return parseWorktrees(data), nil
	})
	if err != nil {
		return goProjects{}, err
	}
	p := goProjects{current: current, paths: roots, checkedOut: make(map[string]bool), byPath: make(map[string]goProject)}
	for i, trees := range groups {
		p.add(trees, roots[i] == current)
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
			p.checkedOut[tree.branch] = true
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
		kind = repoKind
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
