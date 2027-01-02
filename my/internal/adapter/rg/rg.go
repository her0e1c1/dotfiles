package rg

import (
	"context"
	"errors"
	"os/exec"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/util/process"
)

func Files(ctx context.Context, args ...string) ([]string, error) {
	out, err := process.Output(ctx, "rg", args...)
	exit, failed := errors.AsType[*exec.ExitError](err)
	if failed && (exit.ExitCode() == 1 || exit.ExitCode() == 2) {
		err = nil
	}
	if err != nil || out == "" {
		return nil, err
	}
	return strings.Split(out, "\n"), nil
}

func Search(searchCtx context.Context, pattern string, paths []string) *exec.Cmd {
	rgArgs := slices.Concat([]string{"--hidden", "--glob", "!.git", "--line-number", "--null", "-e", pattern, "--"}, paths)
	return process.Command(searchCtx, "rg", rgArgs...)
}

func CheckPattern(ctx context.Context, pattern string) error {
	return exec.CommandContext(ctx, "rg", "-e", pattern, "-").Run()
}

func VisibleFiles(ctx context.Context) (string, error) {
	files, err := process.Output(ctx, "rg", "--no-config", "--files", "--null", "--no-require-git", "-g", "!**/.*")
	if err != nil {
		if exit, ok := errors.AsType[*exec.ExitError](err); ok && exit.ExitCode() == 1 {
			return "", nil
		}
		return "", err
	}
	return files, nil
}

func SortedFiles(ctx context.Context) *exec.Cmd {
	return process.Command(ctx, "rg", "--files", "--sort", "path", "--no-messages")
}
