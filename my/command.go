package main

import (
	"strings"

	"github.com/spf13/cobra"
)

const (
	listAction  = "list"
	purgeAction = "purge"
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
	root.Long = root.Short + `.

Actions that remove things mean the same in every command group:
  rm     Remove the entries you choose` + multiSelectHelp + `
  clean  Remove only what a rule finds no longer needed, never losing work
  purge  Remove what a rule finds, including unsaved or unmerged work`
	root.AddCommand(
		initCommand(),
		copyCommand(),
		openCommand(),
		vimCommand(),
		pathCommand(),
		snippetCommand(),
		branchCommand(),
		grepCommand(),
		markdownCommand(),
		csvCommand(),
		dockerCommand(),
		traefikCommand(),
		portCommand(),
		urlCommand(),
		proxyCommand(),
		ipCommand(),
		goCommand(),
		tmuxCommand(),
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
			Short:   "Check fzf, the clipboard command and the global Git identity",
			Args:    cobra.NoArgs,
			RunE:    doctor,
		},
	)
	addHistoryCommands(root)
	showAliases(root)
	return root
}

func showAliases(root *cobra.Command) {
	for _, cmd := range root.Commands() {
		if len(cmd.Aliases) > 0 {
			cmd.Short += " (" + strings.Join(cmd.Aliases, ", ") + ")"
		}
	}
}

func addHistoryCommands(root *cobra.Command) {
	histories := group(&cobra.Command{
		Use:     "history",
		Aliases: []string{"h"},
		Short:   "Search recent commands, directories, files, repositories and branches",
	}, historyPurgeCommand(visitedDirectories, openedFiles, bashCommands))
	add := func(name string, build func() *cobra.Command) {
		full := build()
		full.Short += " (my " + name + ")"
		histories.AddCommand(full)

		shortcut := build()
		shortcut.Use = name + strings.TrimPrefix(shortcut.Use, shortcut.Name())
		shortcut.Hidden = true
		root.AddCommand(shortcut)
	}
	add("hc", commandHistory)
	add("hd", directoryHistory)
	add("hf", fileHistory)
	add("hr", repositoryHistory)
	add("hb", branchHistory)
	root.AddCommand(histories)
}

func withDefault(parent, action *cobra.Command, others ...*cobra.Command) *cobra.Command {
	parent.Args = action.Args
	parent.RunE = action.RunE
	parent.AddCommand(action)
	parent.AddCommand(others...)
	return parent
}

func group(parent *cobra.Command, children ...*cobra.Command) *cobra.Command {
	parent.Args = cobra.NoArgs
	parent.RunE = func(cmd *cobra.Command, _ []string) error { return cmd.Help() }
	parent.AddCommand(children...)
	return parent
}
