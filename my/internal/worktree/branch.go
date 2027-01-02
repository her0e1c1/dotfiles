package worktree

import (
	"context"
	"fmt"
	"os"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/process"
)

type CheckoutConflictError string

func (e CheckoutConflictError) Error() string {
	return string(e)
}

func CheckoutPath(ctx context.Context, b git.Branch, trees []git.Worktree) (string, error) {
	return checkoutPath(ctx, b, trees, "", false)
}

func checkoutPath(
	ctx context.Context, b git.Branch, trees []git.Worktree, copyFrom string, suffix bool,
) (string, error) {
	if err := validateBranch(ctx, b.Name); err != nil {
		return "", err
	}
	if err := checkUpstream(ctx, b); err != nil {
		return "", err
	}
	if !suffix {
		if dir, err := existingPath(trees, b.Name); err != nil || dir != "" {
			return dir, err
		}
	}
	dir, err := PathForBranch(trees[0].Path, b.Name)
	if err != nil {
		return "", err
	}
	if _, statErr := os.Lstat(dir); !suffix && !os.IsNotExist(statErr) {
		return "", CheckoutConflictError("worktree path unavailable or already in use: " + dir)
	}
	return createWorktree(ctx, b, dir, copyFrom, suffix)
}

func existingPath(trees []git.Worktree, name string) (string, error) {
	for _, tree := range trees {
		if tree.Branch == name {
			if tree.Unavailable || !fsutil.Directory(tree.Path) {
				return "", CheckoutConflictError(fmt.Sprintf("unavailable worktree %q", tree.Path))
			}
			return tree.Path, nil
		}
	}
	return "", nil
}

func checkUpstream(ctx context.Context, b git.Branch) error {
	if b.Remote == "" || !git.HasRef(ctx, b.LocalRef()) {
		return nil
	}
	upstream, err := process.Output(ctx, "git", "for-each-ref", "--format=%(upstream)", b.LocalRef())
	if err != nil {
		return err
	}
	if upstream != b.Ref() {
		return CheckoutConflictError(fmt.Sprintf("local %q does not track %s/%s", b.Name, b.Remote, b.Name))
	}
	return nil
}
