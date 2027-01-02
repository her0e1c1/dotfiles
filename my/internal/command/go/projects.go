package gocmd

import (
	"cmp"
	"context"
	"fmt"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/filesystem"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
	"github.com/her0e1c1/dotfiles/my/internal/core/lines"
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
	rows, err := git.ReadInOrder(ctx, filesystem.WithoutCurrent(p.Paths), func(path string) (string, error) {
		return statusRow(ctx, p, path, dirty), nil
	})
	return lines.Unique(rows), err
}

func statusRow(ctx context.Context, p *git.Projects, path string, dirty bool) string {
	label := label(p, path)
	if label == "" {
		return ""
	}
	count, err := git.QuietChangeCountAt(ctx, path)
	if err != nil || dirty && count == 0 {
		return ""
	}
	status := "clean"
	if count > 0 {
		status = fmt.Sprintf("dirty (%d)", count)
	}
	return label + "  " + status + "\t" + path
}
