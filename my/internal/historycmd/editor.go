package historycmd

import (
	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

func (c commands) vimCommand() *cobra.Command {
	return &cobra.Command{
		Use:     "vim [--] [arguments ...]",
		Aliases: []string{"v"},
		Short:   "Pick a recent file, create or open a file, or pass arguments to $EDITOR",
		RunE: func(cmd *cobra.Command, args []string) error {
			ctx := cmd.Context()
			if len(args) == 0 {
				return c.fileSource().pick(ctx, c.pick, nil)
			}
			if len(args) > 1 || history.EditorOption(args[0]) || fsutil.Directory(args[0]) {
				return c.sh.Edit(ctx, args...)
			}
			if !fsutil.RegularFile(args[0]) {
				if err := process.Run(ctx, "touch", "--", args[0]); err != nil {
					return err
				}
			}
			return history.OpenFile(ctx, c.sh, args[0], "")
		},
	}
}
