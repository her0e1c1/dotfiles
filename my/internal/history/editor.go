package history

import (
	"context"
	"fmt"
	"log"
	"os"
	"path/filepath"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
)

func OpenFile(ctx context.Context, sh shell.Shell, path, line string) error {
	if !fsutil.RegularFile(path) {
		return fmt.Errorf("%s doesn't exist", path)
	}
	Record(path)
	var dir string
	editor := os.Getenv("EDITOR")
	if editor == "nvim" || filepath.IsAbs(editor) && filepath.Base(editor) == "nvim" {
		abs, err := filepath.Abs(path)
		if err != nil {
			return err
		}
		if root, err := git.QuietRootAt(ctx, filepath.Dir(abs)); err == nil {
			dir, path = root, abs
		}
	}
	return sh.Edit(ctx, dir, EditorFileArgs(path, line)...)
}

func Record(path string) {
	if err := RecordVisit(path); err != nil {
		log.New(os.Stderr, "", 0).Print(err)
	}
}

func EditorFileArgs(path, line string) []string {
	if EditorOption(path) {
		path = "./" + path
	}
	if line == "" {
		return []string{path}
	}
	return []string{path, "+" + line}
}

func EditorOption(arg string) bool {
	return strings.HasPrefix(arg, "-") || strings.HasPrefix(arg, "+")
}
