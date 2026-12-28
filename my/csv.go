package main

import "github.com/spf13/cobra"

func csvCommand() *cobra.Command {
	return &cobra.Command{
		Use:                "csv [flags] [--] [file]",
		Short:              "View a CSV file or standard input in csvlens",
		DisableFlagParsing: true,
		RunE: func(cmd *cobra.Command, args []string) error {
			return run(cmd.Context(), "csvlens", args...)
		},
	}
}
