package git

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/filesystem"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

func ContainsWorktree(dir string, trees []Worktree) bool {
	for _, tree := range trees {
		for parent := filepath.Dir(tree.Path); parent != filepath.Dir(parent); parent = filepath.Dir(parent) {
			if filesystem.SameDirectory(parent, dir) {
				return true
			}
		}
	}
	return false
}

func Removable(ctx context.Context, tree Worktree, trees []Worktree, current string) bool {
	if tree.Locked || tree.Unavailable || filesystem.SameDirectory(tree.Path, trees[0].Path) ||
		filesystem.SameDirectory(tree.Path, current) || ContainsWorktree(tree.Path, trees) {
		return false
	}
	root, err := QuietRootAt(ctx, tree.Path)
	return err == nil && filesystem.SameDirectory(root, tree.Path)
}

func RemoveWorktree(ctx context.Context, tree Worktree, current string, force bool) error {
	trees, err := ReadWorktrees(ctx)
	if err != nil {
		return err
	}
	if !slices.Contains(trees, tree) || !Removable(ctx, tree, trees, current) {
		return fmt.Errorf("my worktree: worktree changed, refusing to remove %q", tree.Path)
	}
	args := []string{"worktree", "remove"}
	if force {
		args = append(args, "--force")
	}
	return process.Run(ctx, "git", append(args, "--", tree.Path)...)
}

func PruneWorktrees(ctx context.Context) error {
	return process.Run(ctx, "git", "worktree", "prune")
}

type Worktree struct {
	Path, Branch, Head  string
	Locked, Unavailable bool
}

func ReadWorktrees(ctx context.Context) ([]Worktree, error) {
	data, err := process.Output(ctx, "git", "worktree", "list", "--porcelain", "-z")
	if err != nil {
		return nil, err
	}
	trees := parseWorktrees(data)
	if len(trees) == 0 {
		return nil, errors.New("my worktree: no worktrees found")
	}
	return trees, nil
}

func parseWorktrees(data string) []Worktree {
	var trees []Worktree
	for block := range strings.SplitSeq(data, "\x00\x00") {
		var tree Worktree
		for field := range strings.SplitSeq(block, "\x00") {
			key, value, _ := strings.Cut(field, " ")
			switch key {
			case "worktree":
				tree.Path = value
			case "HEAD":
				tree.Head = value
			case "branch":
				tree.Branch = strings.TrimPrefix(value, "refs/heads/")
			case "locked":
				tree.Locked = true
			case "bare", "prunable":
				tree.Unavailable = true
			}
		}
		if tree.Path == "" {
			continue
		}
		if path, err := filepath.EvalSymlinks(tree.Path); err == nil {
			tree.Path = path
		}
		trees = append(trees, tree)
	}
	return trees
}
