package navigate

import (
	"cmp"
	"context"
	"fmt"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/lines"
	"github.com/her0e1c1/dotfiles/my/internal/process"
)

func label(p *git.Projects, path string) string {
	project, ok := p.ByPath[path]
	if !ok {
		return ""
	}
	kind := "wt"
	if path == project.Main {
		kind = "repo"
	}
	return "[" + kind + "] " + cmp.Or(project.Branch, "(detached)")
}

func projectRows(ctx context.Context, p *git.Projects, dirty bool) ([]string, error) {
	rows, err := git.ReadInOrder(ctx, fsutil.WithoutCurrent(p.Paths), func(path string) (string, error) {
		return statusRow(ctx, p, path, dirty), nil
	})
	return lines.Unique(rows), err
}

func statusRow(ctx context.Context, p *git.Projects, path string, dirty bool) string {
	label := label(p, path)
	if label == "" {
		return ""
	}
	changes, err := process.QuietOutput(ctx, "git", "--no-optional-locks", "-C", path, "status", "--porcelain",
		"--untracked-files=normal", "--ignore-submodules=none")
	if err != nil || dirty && changes == "" {
		return ""
	}
	status := "clean"
	if changes != "" {
		status = fmt.Sprintf("dirty (%d)", strings.Count(changes, "\n")+1)
	}
	return label + "  " + status + "\t" + path
}
