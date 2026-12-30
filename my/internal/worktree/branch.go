package worktree

import (
	"context"
	"fmt"
	"os"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/process"
)

type Branch struct {
	Name, Remote string
}

type CheckoutConflictError string

func (e CheckoutConflictError) Error() string {
	return string(e)
}

func (b Branch) Ref() string {
	if b.Remote == "" {
		return b.localRef()
	}
	return "refs/remotes/" + b.Remote + "/" + b.Name
}

func (b Branch) CheckoutPath(ctx context.Context, trees []git.Worktree) (string, error) {
	if err := b.checkUpstream(ctx); err != nil {
		return "", err
	}
	for _, tree := range trees {
		if tree.Branch == b.Name {
			if tree.Unavailable || !fsutil.Directory(tree.Path) {
				return "", CheckoutConflictError(fmt.Sprintf("unavailable worktree %q", tree.Path))
			}
			return tree.Path, nil
		}
	}
	if err := validateBranch(ctx, b.Name); err != nil {
		return "", err
	}
	dir, err := pathForBranch(trees[0].Path, b.Name)
	if err != nil {
		return "", err
	}
	if _, statErr := os.Lstat(dir); !os.IsNotExist(statErr) {
		return "", CheckoutConflictError("worktree path unavailable or already in use: " + dir)
	}
	return b.createWorktree(ctx, dir, "", false)
}

func (b Branch) localRef() string {
	return "refs/heads/" + b.Name
}

func (b Branch) checkUpstream(ctx context.Context) error {
	if b.Remote == "" || !git.HasRef(ctx, b.localRef()) {
		return nil
	}
	upstream, err := process.Output(ctx, "git", "for-each-ref", "--format=%(upstream)", b.localRef())
	if err != nil {
		return err
	}
	if upstream != b.Ref() {
		return CheckoutConflictError(fmt.Sprintf("local %q does not track %s/%s", b.Name, b.Remote, b.Name))
	}
	return nil
}
