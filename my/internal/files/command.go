package files

import (
	"context"
	"io"

	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/spf13/cobra"
)

type singlePicker interface {
	One(ctx context.Context, rows []string, menu *picker.Menu) (string, error)
}

type matchPicker interface {
	Grep(ctx context.Context, matches io.Reader) (string, error)
}

type filePicker interface {
	singlePicker
	matchPicker
}

func AddCommands(root *cobra.Command, pick filePicker) {
	root.AddCommand(grepCommand(pick), markdownCommand(pick), csvCommand(), replaceCommand(), viewCommand(pick))
}
