package files

import (
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

func AddCommands(root *cobra.Command, pick picker.Picker, sh shell.Shell) {
	root.AddCommand(
		openCommand(sh), grepCommand(pick, sh), markdownCommand(pick), csvCommand(), replaceCommand(), viewCommand(pick),
	)
}
