package main

import "github.com/spf13/cobra"

// Dispatch, the help and Tab completion all come from this tree.
func newCommand() *cobra.Command {
	root := &cobra.Command{
		Use:   "my",
		Short: "Search recent work, manage history and check the shell setup",
		PersistentPreRunE: func(cmd *cobra.Command, _ []string) error {
			// Cobra checks these only after this function.
			if err := cmd.ValidateFlagGroups(); err != nil {
				return err
			}
			// The arguments are right. From here on, a failure is not a mistake in the usage,
			// and a failed child process has already printed its own message.
			cmd.SilenceErrors, cmd.SilenceUsage = true, true
			return nil
		},
		// completion.sh asks the binary itself.
		CompletionOptions: cobra.CompletionOptions{DisableDefaultCmd: true},
	}
	root.AddCommand(
		commandHistory(),
		directoryHistory(),
		fileHistory(),
		repositoryHistory(),
		branchHistory(),
		portCommand(),
		ipCommand(),
		&cobra.Command{
			Use:   "go [--] [query]",
			Short: "Pick a recent repository, directory, file or branch and go there",
			RunE:  navigate,
		},
		replaceCommand(),
		worktreeCommand(),
		&cobra.Command{
			Use:   "env",
			Short: "Show the active mise, Git, Docker, Google Cloud and kubectl settings",
			Args:  cobra.NoArgs,
			RunE:  env,
		},
		&cobra.Command{
			Use:   "doctor",
			Short: "Check the current shell and the dotfiles installation",
			Args:  cobra.NoArgs,
			RunE:  doctor,
		},
	)
	return root
}

// The parent of commands with no default among them. Cobra would accept an unknown word after a
// parent that does not run anything.
func group(parent *cobra.Command, children ...*cobra.Command) *cobra.Command {
	parent.Args = cobra.NoArgs
	parent.RunE = func(cmd *cobra.Command, _ []string) error { return cmd.Help() }
	parent.AddCommand(children...)
	return parent
}
