package historycmd

import (
	"errors"
	"strconv"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

func (c commands) openCommand() *cobra.Command {
	const maxOpenArgs = 2
	return &cobra.Command{
		Use:     "open [--] file [line]",
		Aliases: []string{"o"},
		Short:   "Record an existing file and open it in $EDITOR at an optional line",
		Args:    cobra.RangeArgs(1, maxOpenArgs),
		RunE: func(cmd *cobra.Command, args []string) error {
			if len(args) == 1 {
				return history.OpenFile(cmd.Context(), c.sh, args[0], "")
			}
			if n, err := strconv.ParseUint(args[1], 10, 64); err != nil || n == 0 {
				return errors.New("my open: line must be a positive integer")
			}
			return history.OpenFile(cmd.Context(), c.sh, args[0], args[1])
		},
	}
}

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
