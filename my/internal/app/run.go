package app

import (
	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/her0e1c1/dotfiles/my/internal/snippet"
)

func Run(args []string) int {
	const usageErrorExit = 2
	if len(args) > 0 {
		switch args[0] {
		case "--shell":
			shell.Setup()
			snippet.PrepareShell()
			args = args[1:]
		case "--record":
			const recordArgCount = 2
			if len(args) != recordArgCount {
				return usageErrorExit
			}
			return process.Report(history.RecordVisit(args[1]))
		}
	}
	root := Command()
	root.SetArgs(args)
	cmd, err := root.ExecuteC()
	if err != nil && !cmd.SilenceErrors {
		return usageErrorExit
	}
	return process.Report(err)
}
