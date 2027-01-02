package watch

import (
	"cmp"
	"context"
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/navigation/tmux"
	"github.com/her0e1c1/dotfiles/my/internal/process"
)

const unavailable = "unavailable"

type changes struct {
	modified, untracked int
	latest              time.Time
}

func (c *changes) status(root string, found []git.Change) {
	for _, change := range found {
		if change.Untracked {
			c.untracked++
		} else {
			c.modified++
		}
		path := filepath.Join(root, change.Path)
		if info, err := os.Lstat(path); err == nil && info.ModTime().After(c.latest) {
			c.latest = info.ModTime()
		}
	}
}

func summary(ctx context.Context, tree git.Worktree) string {
	found, err := git.QuietChangesAt(ctx, tree.Path)
	if err != nil {
		return unavailable
	}
	var c changes
	c.status(tree.Path, found)
	if c.modified+c.untracked == 0 {
		return "clean"
	}
	delta := ""
	if c.modified > 0 && strings.Trim(tree.Head, "0") != "" {
		stat, err := git.QuietDiffStatAt(ctx, tree.Path, tree.Head)
		if err != nil {
			return unavailable
		}
		delta = fmt.Sprintf(" +%d -%d", stat.Added, stat.Deleted)
	}
	latest := ""
	if !c.latest.IsZero() {
		latest = " " + c.latest.Format("01-02 15:04:05")
	}
	return fmt.Sprintf("%d modified %d untracked%s%s", c.modified, c.untracked, delta, latest)
}

func (v *view) gitRow(ctx context.Context, tree git.Worktree, root string) row {
	branch := cmp.Or(tree.Branch, "(detached)")
	marker := " "
	if tree.Path == root {
		marker = "*"
	}
	dir := filepath.Join(filepath.Base(filepath.Dir(tree.Path)), filepath.Base(tree.Path))
	name := fmt.Sprintf("%s %s [%s] ", marker, dir, branch)
	if tree.Unavailable {
		return row{key: tree.Path, text: name + unavailable, action: nil}
	}
	if tree.Locked {
		name += "locked "
	}
	return row{
		key: tree.Path, text: name + summary(ctx, tree),
		action: func(ctx context.Context) error { return v.sh.ChangeDirectory(ctx, tree.Path) },
	}
}

func (v *view) worktrees(ctx context.Context, trees []git.Worktree, root string) ([]row, error) {
	sessions, err := tmux.WorktreeSessions(ctx)
	return git.ReadInOrder(ctx, trees, func(tree git.Worktree) (row, error) {
		item := v.gitRow(ctx, tree, root)
		status := cmp.Or(sessions[tree.Path].Status, "-")
		if err != nil {
			status = unavailable
		}
		item.text += "  tmux " + status
		return item, nil
	})
}

func worktreeAction(ctx context.Context, path string, key byte) error {
	switch key {
	case 'd':
		return process.Run(ctx, "git", "-C", path, "diff", "HEAD", "--")
	case 'o':
		return desktop.OpenURL(ctx, path)
	case 't':
		return tmux.OpenWorktree(ctx, path)
	}
	return nil
}
