package desktop

import (
	"context"
	"errors"
	"io"
	"os"
	"runtime"

	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
	"golang.org/x/text/encoding/unicode"
	"golang.org/x/text/transform"
)

func CopyCommand() *cobra.Command {
	return &cobra.Command{
		Use:     "copy [--] [arguments ...]",
		Aliases: []string{"cp"},
		Short:   "Copy standard input to the clipboard with pbcopy or clip.exe",
		RunE: func(cmd *cobra.Command, args []string) error {
			return Copy(cmd.Context(), os.Stdin, args...)
		},
	}
}

func Copy(ctx context.Context, input io.Reader, args ...string) error {
	if process.HasCommand("pbcopy") {
		return process.RunWithInput(ctx, input, "pbcopy", args...)
	}
	if process.HasCommand("clip.exe") {
		encoder := unicode.UTF16(unicode.LittleEndian, unicode.IgnoreBOM).NewEncoder()
		return process.RunWithInput(ctx, transform.NewReader(input, encoder), "clip.exe", args...)
	}
	return errors.New("copy: pbcopy or clip.exe not found")
}

func OpenURL(ctx context.Context, address string) error {
	opener := "xdg-open"
	if process.HasCommand("wslview") {
		opener = "wslview"
	} else if runtime.GOOS == "darwin" {
		opener = "open"
	}
	return process.Run(ctx, opener, address)
}
