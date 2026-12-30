package main

import (
	"os"

	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/her0e1c1/dotfiles/my/internal/snippet"
)

func main() {
	const usageErrorExit = 2
	args := os.Args[1:]
	if len(args) > 0 {
		switch args[0] {
		case "--shell":
			shell.Setup()
			snippet.PrepareShell()
			args = args[1:]
		case "--record":
			const recordArgCount = 2
			if len(args) != recordArgCount {
				os.Exit(usageErrorExit)
			}
			os.Exit(process.Report(history.RecordVisit(args[1])))
		}
	}
	root := newCommand()
	root.SetArgs(args)
	cmd, err := root.ExecuteC()
	if err != nil && !cmd.SilenceErrors {
		os.Exit(usageErrorExit)
	}
	os.Exit(process.Report(err))
}
