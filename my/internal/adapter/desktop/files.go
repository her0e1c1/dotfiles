package desktop

import (
	"context"
	"path/filepath"
	"slices"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

func explicitPath(path string) string {
	if filepath.IsAbs(path) {
		return path
	}
	return "./" + path
}

func Glow(ctx context.Context, file string) error {
	width, err := process.Output(ctx, "tput", "cols")
	if err != nil {
		return err
	}
	return process.Run(ctx, "glow", "--tui", "--width", width, "--", file)
}

func Touch(ctx context.Context, path string) error { return process.Run(ctx, "touch", "--", path) }

func CSV(ctx context.Context, path string) error { return process.Run(ctx, "csvlens", "--", path) }

func TSV(ctx context.Context, path string) error {
	return process.Run(ctx, "csvlens", "--tab-separated", "--", path)
}

func OpenFile(ctx context.Context, path string) error { return OpenURL(ctx, explicitPath(path)) }

func Extractor(name string, args ...string) func(context.Context, string) error {
	return func(ctx context.Context, path string) error {
		return process.Run(ctx, name, append(slices.Clone(args), explicitPath(path))...)
	}
}
