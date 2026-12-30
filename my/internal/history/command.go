package history

import (
	"strings"

	"github.com/spf13/cobra"
)

func AddCommands(root *cobra.Command) {
	histories := &cobra.Command{
		Use:     "history",
		Aliases: []string{"h"},
		Short:   "Search recent commands, directories, files, repositories and branches",
		Args:    cobra.NoArgs,
		RunE:    func(cmd *cobra.Command, _ []string) error { return cmd.Help() },
	}
	histories.AddCommand(purgeCommand(visitedDirectories, openedFiles, bashCommands))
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
	root.AddCommand(openCommand(), vimCommand(), histories)
}
