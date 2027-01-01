package git

import (
	"context"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/process"
)

const originBranches = "refs/remotes/origin/"

func QuietOriginDefaultBranchAt(ctx context.Context, dir string) (string, error) {
	ref, err := process.QuietOutput(ctx, "git", "-C", dir, "symbolic-ref", originBranches+"HEAD")
	if err != nil {
		return "", err
	}
	if name, ok := strings.CutPrefix(ref, originBranches); ok {
		return name, nil
	}
	return "", nil
}

func HasOriginBranch(ctx context.Context, name string) bool {
	return HasRef(ctx, originBranches+name)
}
