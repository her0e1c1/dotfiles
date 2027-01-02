package diagnostics

import "github.com/spf13/cobra"

func AddCommands(root *cobra.Command) {
	root.AddCommand(
		ipCommand(),
		&cobra.Command{
			Use:     "env",
			Aliases: []string{"e"},
			Short:   "Show the active mise, Git and Docker settings",
			Args:    cobra.NoArgs,
			RunE:    env,
		},
		&cobra.Command{
			Use:     "doctor",
			Aliases: []string{"dr"},
			Short:   "Check that the tools my uses are available",
			Args:    cobra.NoArgs,
			RunE:    doctor,
		},
	)
}
