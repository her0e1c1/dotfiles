package files

import "github.com/spf13/cobra"

func AddCommands(root *cobra.Command) {
	root.AddCommand(grepCommand(), markdownCommand(), csvCommand(), replaceCommand(), serveCommand())
}
