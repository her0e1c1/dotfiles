package tmux

import (
	"cmp"
	"context"
	"errors"
	"io"
	"maps"
	"path/filepath"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/tmux"
	"github.com/her0e1c1/dotfiles/my/internal/cli/list"
)

type pane struct {
	target, location, window, command, path, root string
	project                                       git.Project
}

func readPanes(ctx context.Context, omit string) ([]pane, error) {
	data, err := tmux.ListPanes(ctx, tmux.PaneFormat)
	if err != nil {
		return nil, err
	}
	var panes []pane
	for line := range strings.SplitSeq(data, "\n") {
		const fieldCount = 5
		fields, err := tmux.SplitFields(line, fieldCount)
		if err != nil {
			return nil, err
		}
		if strings.HasSuffix(fields[0], "."+omit) {
			continue
		}
		panes = append(panes, pane{
			target: fields[0], location: fields[1], window: fields[2], command: fields[3], path: fields[4],
			root: "", project: git.Project{},
		})
	}
	return panes, nil
}

func scopedPanes(ctx context.Context, omit string, scope scopeFilter) ([]pane, error) {
	panes, err := readPanes(ctx, omit)
	if err != nil {
		return nil, err
	}
	paths := make([]string, len(panes))
	for i := range panes {
		paths[i] = panes[i].path
	}
	checkouts, err := scope.checkouts(ctx, paths, true)
	if err != nil {
		return nil, err
	}
	panes = slices.DeleteFunc(panes, func(p pane) bool {
		_, included := checkouts[p.path]
		return !included
	})
	projects, err := git.ProjectsForCheckouts(ctx, slices.Collect(maps.Values(checkouts)), "")
	if err != nil {
		return nil, err
	}
	for i := range panes {
		panes[i].root = checkouts[panes[i].path].Root
		panes[i].project = projects.ByPath[panes[i].root]
	}
	return panes, nil
}

func worktreeDirectory(root, path string) string {
	rel, err := filepath.Rel(root, path)
	if err != nil || !filepath.IsAbs(root) || !filepath.IsAbs(path) || !filepath.IsLocal(rel) {
		return path
	}
	return rel
}

type paneTable []pane

func (paneTable) Header() []string {
	return []string{"REPO", "BRANCH", "COMMAND", "LOCATION", "WINDOW", "DIR"}
}

func (t paneTable) Rows() [][]string {
	rows := make([][]string, len(t))
	for i := range t {
		p := &t[i]
		name, branch := "-", "-"
		if p.project.Main != "" {
			name = filepath.Base(p.project.Main)
			branch = cmp.Or(p.project.Branch, "(detached)")
		}
		rows[i] = []string{name, branch, p.command, p.location, p.window, worktreeDirectory(p.root, p.path)}
	}
	return rows
}

func listPanes(ctx context.Context, w io.Writer) error {
	panes, err := scopedPanes(ctx, "", scopeFilter{})
	if err != nil {
		return err
	}
	return list.Write(w, paneTable(panes))
}

func (c commands) jumpToPane(ctx context.Context, scope scopeFilter, words []string) error {
	panes, err := scopedPanes(ctx, tmux.CurrentPane(), scope)
	if err != nil {
		return err
	}
	if len(panes) == 0 {
		return errors.New("my tmux: no other panes found")
	}
	header, rows := list.Format(paneTable(panes))
	choices := make([]choice, len(panes))
	for i := range panes {
		choices[i] = choice{target: panes[i].target, path: panes[i].path, row: rows[i]}
	}
	index, _, err := c.pickTarget(ctx, choices, words, "Pane", header)
	if err != nil || index < 0 {
		return err
	}
	return tmux.Enter(ctx, panes[index].target)
}
