package copycmd

import (
	"os"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/desktop"
	"github.com/spf13/cobra"
)

func Command() *cobra.Command {
	return &cobra.Command{
		Use:     "copy [--] [arguments ...]",
		Aliases: []string{"cp"},
		Short:   "Copy standard input to the clipboard with pbcopy or clip.exe",
		RunE: func(cmd *cobra.Command, args []string) error {
			return desktop.Copy(cmd.Context(), os.Stdin, args...)
		},
	}
}
