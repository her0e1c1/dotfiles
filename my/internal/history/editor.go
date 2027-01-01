package history

import (
	"context"
	"errors"
	"fmt"
	"log"
	"os"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

func (c commands) openRecentFile(ctx context.Context, words []string) error {
	files, err := Files()
	if err != nil {
		return err
	}
	selected, err := c.pick.One(ctx, files, picker.Paths("File", words))
	if err != nil {
		return err
	}
	return OpenFile(ctx, c.sh, selected, "")
}

func OpenFile(ctx context.Context, sh shell.Session, path, line string) error {
	if !fsutil.RegularFile(path) {
		return fmt.Errorf("%s doesn't exist", path)
	}
	if err := RecordVisit(path); err != nil {
		log.New(os.Stderr, "", 0).Print(err)
	}
	return sh.Edit(ctx, editorFileArgs(path, line)...)
}

func editorFileArgs(path, line string) []string {
	if editorOption(path) {
		path = "./" + path
	}
	if line == "" {
		return []string{path}
	}
	return []string{path, "+" + line}
}

func editorOption(arg string) bool {
	return strings.HasPrefix(arg, "-") || strings.HasPrefix(arg, "+")
}

func (c commands) openCommand() *cobra.Command {
	const maxOpenArgs = 2
	return &cobra.Command{
		Use:     "open [--] file [line]",
		Aliases: []string{"o"},
		Short:   "Record an existing file and open it in $EDITOR at an optional line",
		Args:    cobra.RangeArgs(1, maxOpenArgs),
		RunE: func(cmd *cobra.Command, args []string) error {
			if len(args) == 1 {
				return OpenFile(cmd.Context(), c.sh, args[0], "")
			}
			if n, err := strconv.ParseUint(args[1], 10, 64); err != nil || n == 0 {
				return errors.New("my open: line must be a positive integer")
			}
			return OpenFile(cmd.Context(), c.sh, args[0], args[1])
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
				return c.openRecentFile(ctx, nil)
			}
			if len(args) > 1 || editorOption(args[0]) || fsutil.Directory(args[0]) {
				return c.sh.Edit(ctx, args...)
			}
			if !fsutil.RegularFile(args[0]) {
				if err := process.Run(ctx, "touch", "--", args[0]); err != nil {
					return err
				}
			}
			return OpenFile(ctx, c.sh, args[0], "")
		},
	}
}
