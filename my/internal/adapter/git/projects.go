package git

import (
	"context"
	"fmt"
	"path/filepath"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/filesystem"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
	"github.com/her0e1c1/dotfiles/my/internal/core/lines"
)

type Projects struct {
	Paths        []string
	ByPath       map[string]Project
	CurrentTrees []Worktree
}

type Project struct {
	Main, Branch string
}

func ProjectsForPaths(ctx context.Context, paths []string, current Checkout) (Projects, error) {
	checkouts, err := ReadCheckouts(ctx, paths)
	if err != nil {
		return Projects{}, err
	}
	return ProjectsForCheckouts(ctx, append(checkouts, current), current.CommonDir)
}

func ProjectsForCheckouts(ctx context.Context, checkouts []Checkout, currentRepo string) (Projects, error) {
	var repos []Checkout
	var paths []string
	seen := make(map[string]bool)
	for _, checkout := range checkouts {
		if checkout.Root == "" {
			continue
		}
		paths = append(paths, checkout.Root)
		if !seen[checkout.CommonDir] {
			seen[checkout.CommonDir] = true
			repos = append(repos, checkout)
		}
	}
	groups, err := ReadInOrder(ctx, repos, func(repo Checkout) ([]Worktree, error) {
		data, readErr := process.QuietOutput(ctx, "git", "-C", repo.Root, "worktree", "list", "--porcelain", "-z")
		if readErr != nil {
			return nil, fmt.Errorf("list worktrees in %q: %w", repo.Root, readErr)
		}
		return parseWorktrees(data), nil
	})
	if err != nil {
		return Projects{}, err
	}
	p := Projects{Paths: paths, ByPath: make(map[string]Project), CurrentTrees: nil}
	for i, trees := range groups {
		p.add(trees, repos[i].CommonDir == currentRepo)
	}
	p.Paths = lines.Unique(p.Paths)
	return p, nil
}

func (p *Projects) ContainsDirectory(ctx context.Context, dir string) bool {
	for parent := dir; parent != filepath.Dir(parent); parent = filepath.Dir(parent) {
		if p.ByPath[parent].Main != "" {
			root, gitErr := QuietRootAt(ctx, dir)
			return gitErr == nil && p.ByPath[root].Main != ""
		}
	}
	return false
}

func (p *Projects) add(trees []Worktree, current bool) {
	for _, tree := range trees {
		if tree.Unavailable || !filesystem.Directory(tree.Path) {
			continue
		}
		if current {
			p.CurrentTrees = append(p.CurrentTrees, tree)
		}
		p.Paths = append(p.Paths, tree.Path)
		p.ByPath[tree.Path] = Project{Main: trees[0].Path, Branch: tree.Branch}
	}
}
