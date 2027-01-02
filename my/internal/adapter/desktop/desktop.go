package desktop

import (
	"context"
	"errors"
	"io"
	"runtime"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
	"github.com/her0e1c1/dotfiles/my/internal/core/tcp"
	"golang.org/x/text/encoding/unicode"
	"golang.org/x/text/transform"
)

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

func OpenPort(ctx context.Context, number string) error {
	return OpenURL(ctx, tcp.LocalURL(number))
}
