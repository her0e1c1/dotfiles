package git

import (
	"context"

	"github.com/her0e1c1/dotfiles/my/internal/process"
)

func CurrentBranch(ctx context.Context) (string, error) {
	return process.Output(ctx, "git", "branch", "--show-current")
}

func QuietCurrentBranchAt(ctx context.Context, dir string) (string, error) {
	return process.QuietOutput(ctx, "git", "-C", dir, "branch", "--show-current")
}

func QuietShortHeadAt(ctx context.Context, dir string) (string, error) {
	return process.QuietOutput(ctx, "git", "-C", dir, "rev-parse", "--short", "HEAD")
}
