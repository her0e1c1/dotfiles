package main

import (
	"strings"

	"github.com/spf13/cobra"
)

func newCommand() *cobra.Command {
	root := &cobra.Command{
		Use:   "my",
		Short: "Search recent work, manage history and check the shell setup",
		PersistentPreRunE: func(cmd *cobra.Command, _ []string) error {
			if err := cmd.ValidateFlagGroups(); err != nil {
				return err
			}
			cmd.SilenceErrors, cmd.SilenceUsage = true, true
			return nil
		},
		CompletionOptions: cobra.CompletionOptions{DisableDefaultCmd: true},
	}
	root.AddCommand(
		initCommand(),
		configCommand(),
		copyCommand(),
		openCommand(),
		vimCommand(),
		pathCommand(),
		commandHistory(),
		directoryHistory(),
		fileHistory(),
		repositoryHistory(),
		branchHistory(),
		branchCommand(),
		grepCommand(),
		markdownCommand(),
		dockerCommand(),
		portCommand(),
		proxyCommand(),
		ipCommand(),
		&cobra.Command{
			Use:     "go [--] [query]",
			Aliases: []string{"g"},
			Short:   "Pick a recent repository, directory, file or branch and go there",
			RunE:    navigate,
		},
		replaceCommand(),
		worktreeCommand(),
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
			Short:   "Check the current shell and the dotfiles installation",
			Args:    cobra.NoArgs,
			RunE:    doctor,
		},
	)
	for _, cmd := range root.Commands() {
		if len(cmd.Aliases) > 0 {
			cmd.Short += " (" + strings.Join(cmd.Aliases, ", ") + ")"
		}
	}
	return root
}

func group(parent *cobra.Command, children ...*cobra.Command) *cobra.Command {
	parent.Args = cobra.NoArgs
	parent.RunE = func(cmd *cobra.Command, _ []string) error { return cmd.Help() }
	parent.AddCommand(children...)
	return parent
}
