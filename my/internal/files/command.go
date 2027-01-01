package files

import (
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/spf13/cobra"
)

func AddCommands(root *cobra.Command, pick picker.Picker) {
	root.AddCommand(grepCommand(pick), markdownCommand(pick), csvCommand(), replaceCommand(), viewCommand(pick))
}
