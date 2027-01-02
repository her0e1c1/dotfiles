package rg

import (
	"context"
	"errors"
	"os"
	"os/exec"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

func Files(ctx context.Context, args ...string) ([]string, error) {
	cmd := exec.CommandContext(ctx, "rg", args...)
	cmd.Stderr = os.Stderr
	out, err := cmd.Output()
	exit, failed := errors.AsType[*exec.ExitError](err)
	if failed && (exit.ExitCode() == 1 || exit.ExitCode() == 2) {
		err = nil
	}
	if err != nil || len(out) == 0 {
		return nil, err
	}
	return strings.Split(strings.TrimRight(string(out), "\n"), "\n"), nil
}

func Search(searchCtx context.Context, pattern string, paths []string) *exec.Cmd {
	rgArgs := slices.Concat([]string{"--hidden", "--glob", "!.git", "--line-number", "--null", "-e", pattern, "--"}, paths)
	search := exec.CommandContext(searchCtx, "rg", rgArgs...)
	search.Stderr = os.Stderr
	return search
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
	cmd := exec.CommandContext(ctx, "rg", "--files", "--sort", "path", "--no-messages")
	cmd.Stderr = os.Stderr
	return cmd
}
