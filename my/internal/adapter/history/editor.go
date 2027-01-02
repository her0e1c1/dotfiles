package history

import (
	"context"
	"fmt"
	"log"
	"os"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/filesystem"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
)

func OpenFile(ctx context.Context, sh shell.Shell, path, line string) error {
	if !filesystem.RegularFile(path) {
		return fmt.Errorf("%s doesn't exist", path)
	}
	Record(path)
	return sh.Edit(ctx, EditorFileArgs(path, line)...)
}

func Record(path string) {
	if err := RecordVisit(path); err != nil {
		log.New(os.Stderr, "", 0).Print(err)
	}
}

func EditorFileArgs(path, line string) []string {
	path = EditorPath(path)
	if line == "" {
		return []string{path}
	}
	return []string{path, "+" + line}
}

func EditorOption(arg string) bool {
	return strings.HasPrefix(arg, "-") || strings.HasPrefix(arg, "+")
}

func EditorPath(path string) string {
	if EditorOption(path) {
		return "./" + path
	}
	return path
}
