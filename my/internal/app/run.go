package app

import (
	"context"
	"errors"
	"io"
	"os"
	"slices"
	"syscall"

	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
)

func Run(args []string) int {
	var script io.Writer
	const usageErrorExit = 2
	if len(args) > 0 {
		switch args[0] {
		case "--shell":
			const shellFD = 3
			syscall.CloseOnExec(shellFD)
			script = os.NewFile(shellFD, "my bash script")
			args = args[1:]
		case "--after-cd":
			return process.Report(afterCD(context.Background(), args[1:]))
		case "--record":
			const recordArgCount = 2
			if len(args) != recordArgCount {
				return usageErrorExit
			}
			return process.Report(history.RecordVisit(args[1]))
		}
	}
	root := Command(shell.New(script))
	root.SetArgs(args)
	cmd, err := root.ExecuteC()
	if err != nil && !cmd.SilenceErrors {
		return usageErrorExit
	}
	if errors.Is(err, picker.ErrEmpty) {
		return 1
	}
	return process.Report(err)
}

func afterCD(ctx context.Context, actions []string) error {
	if slices.Contains(actions, "--ls") {
		if err := process.Run(ctx, "ls"); err != nil {
			return err
		}
	}
	if slices.Contains(actions, "--git-status") {
		if _, err := git.QuietRootAt(ctx, "."); err == nil {
			return process.Run(ctx, "git", "status", "--short", "--branch")
		}
	}
	return nil
}
