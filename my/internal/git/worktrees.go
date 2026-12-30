package git

import (
	"context"
	"errors"
	"path/filepath"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/process"
)

func ContainsWorktree(dir string, trees []Worktree) bool {
	for _, tree := range trees {
		path, err := filepath.EvalSymlinks(tree.Path)
		if err != nil {
			path = tree.Path
		}
		for parent := filepath.Dir(path); parent != filepath.Dir(parent); parent = filepath.Dir(parent) {
			if fsutil.SameDirectory(parent, dir) {
				return true
			}
		}
	}
	return false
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
		if tree.Path != "" {
			trees = append(trees, tree)
		}
	}
	return trees
}
