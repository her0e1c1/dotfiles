package main

import (
	_ "embed"
	"fmt"
	"os"

	"github.com/spf13/cobra"
)

//go:embed init.bash
var bashInit string

func initCommand() *cobra.Command {
	return &cobra.Command{
		Use:     "init bash",
		Short:   "Print Bash functions, completions and a prompt hook",
		Example: `  eval "$(my init bash)"`,
		Long: "Load the integration in Bash to change directories in the current shell. " +
			"Without it, navigation commands print the selected directory. " +
			"It adds no aliases or key bindings. " +
			"After initialization, define __my_after_cd to run a function after each successful directory change by my.",
		ValidArgs: []string{"bash"},
		Args:      cobra.MatchAll(cobra.ExactArgs(1), cobra.OnlyValidArgs),
		RunE: func(*cobra.Command, []string) error {
			path, err := os.Executable()
			if err != nil {
				return err
			}
			_, err = fmt.Printf("__my_bin=%s\n%s", shellQuote(path), bashInit)
			return err
		},
	}
}
