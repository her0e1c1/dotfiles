package files

import (
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

func csvCommand() *cobra.Command {
	return &cobra.Command{
		Use:                "csv [flags] [--] [file]",
		Short:              "View a CSV file or standard input in csvlens",
		DisableFlagParsing: true,
		RunE: func(cmd *cobra.Command, args []string) error {
			return process.Run(cmd.Context(), "csvlens", args...)
		},
	}
}
