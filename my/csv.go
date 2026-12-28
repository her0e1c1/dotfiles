package main

import "github.com/spf13/cobra"

func csvCommand() *cobra.Command {
	return group(&cobra.Command{
		Use:   "csv",
		Short: "Browse CSV data in the terminal",
	},
		&cobra.Command{
			Use:                "view [flags] [--] [file]",
			Short:              "View a file or standard input in csvlens",
			DisableFlagParsing: true,
			RunE: func(cmd *cobra.Command, args []string) error {
				return run(cmd.Context(), "csvlens", args...)
			},
		})
}
