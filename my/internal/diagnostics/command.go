package diagnostics

import "github.com/spf13/cobra"

func AddCommands(root *cobra.Command) {
	root.AddCommand(
		ipCommand(),
		&cobra.Command{
			Use:     "env",
			Aliases: []string{"e"},
			Short:   "Show the active mise, Git, Docker, Google Cloud and kubectl settings",
			Args:    cobra.NoArgs,
			RunE:    env,
		},
		&cobra.Command{
			Use:     "doctor",
			Aliases: []string{"dr"},
			Short:   "Check fzf, the clipboard command and the global Git identity",
			Args:    cobra.NoArgs,
			RunE:    doctor,
		},
	)
}
