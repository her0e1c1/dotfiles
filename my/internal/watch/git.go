package watch

import (
	"cmp"
	"context"
	"fmt"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/her0e1c1/dotfiles/my/internal/tmux"
)

const unavailable = "unavailable"

type changes struct {
	modified, untracked, added, deleted int
	latest                              time.Time
}

func (c *changes) status(root, data string) {
	for record := range strings.SplitSeq(data, "\x00") {
		const prefix = 3
		if len(record) <= prefix {
			continue
		}
		if strings.HasPrefix(record, "?? ") {
			c.untracked++
		} else {
			c.modified++
		}
		path := filepath.Join(root, record[prefix:])
		if info, err := os.Lstat(path); err == nil && info.ModTime().After(c.latest) {
			c.latest = info.ModTime()
		}
	}
}

func (c *changes) diff(data string) {
	for record := range strings.SplitSeq(data, "\x00") {
		plus, rest, _ := strings.Cut(record, "\t")
		minus, _, _ := strings.Cut(rest, "\t")
		added, e1 := strconv.Atoi(plus)
		deleted, e2 := strconv.Atoi(minus)
		if e1 != nil || e2 != nil {
			continue
		}
		c.added += added
		c.deleted += deleted
	}
}

func summary(ctx context.Context, tree git.Worktree) string {
	status, err := process.QuietOutput(ctx, "git", "--no-optional-locks", "-C", tree.Path, "status",
		"--porcelain=v1", "-z", "--no-renames", "--untracked-files=all")
	if err != nil {
		return unavailable
	}
	var c changes
	c.status(tree.Path, status)
	if c.modified+c.untracked == 0 {
		return "clean"
	}
	delta := ""
	if c.modified > 0 && strings.Trim(tree.Head, "0") != "" {
		data, err := process.QuietOutput(ctx, "git", "-C", tree.Path, "diff", "--no-ext-diff", "--no-textconv",
			"--no-renames", "--numstat", "-z", tree.Head, "--")
		if err != nil {
			return unavailable
		}
		c.diff(data)
		delta = fmt.Sprintf(" +%d -%d", c.added, c.deleted)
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
		return shell.OpenURL(ctx, path)
	case 't':
		return tmux.OpenWorktree(ctx, path)
	}
	return nil
}
