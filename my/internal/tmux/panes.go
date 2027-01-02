package tmux

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"io"
	"maps"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"text/tabwriter"

	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/process"
)

type pane struct {
	target, location, window, command, path, root string
	project                                       git.Project
}

const paneFormat = "#{session_id}:#{window_id}.#{pane_id}\t" +
	"#{" + escapes + "session_name}:#{window_index}.#{pane_index}\t" +
	"#{" + escapes + "window_name}\t" +
	"#{" + escapes + "pane_current_command}\t" +
	"#{" + escapes + "pane_current_path}"

func readPanes(ctx context.Context, omit string) ([]pane, error) {
	data, err := process.Output(ctx, "tmux", "list-panes", "-a", "-F", paneFormat)
	if err != nil {
		return nil, err
	}
	var panes []pane
	for line := range strings.SplitSeq(data, "\n") {
		const fieldCount = 5
		fields, err := splitFields(line, fieldCount)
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

func paneRows(panes []pane) (string, []string, error) {
	var table strings.Builder
	const padding = 2
	writer := tabwriter.NewWriter(&table, 0, 0, padding, ' ', 0)
	if _, err := fmt.Fprintln(writer, "REPO\tBRANCH\tCOMMAND\tLOCATION\tWINDOW\tDIR"); err != nil {
		return "", nil, err
	}
	for i := range panes {
		p := &panes[i]
		name, branch := "-", "-"
		if p.project.Main != "" {
			name = filepath.Base(p.project.Main)
			branch = cmp.Or(p.project.Branch, "(detached)")
		}
		dir := worktreeDirectory(p.root, p.path)
		if _, err := fmt.Fprintf(writer, "%s\t%s\t%s\t%s\t%s\t%s\n",
			display(name), display(branch), display(p.command),
			display(p.location), display(p.window), display(dir)); err != nil {
			return "", nil, err
		}
	}
	if err := writer.Flush(); err != nil {
		return "", nil, err
	}
	lines := strings.Split(strings.TrimSuffix(table.String(), "\n"), "\n")
	return lines[0], lines[1:], nil
}

func listPanes(ctx context.Context, w io.Writer) error {
	panes, err := scopedPanes(ctx, "", scopeFilter{})
	if err != nil {
		return err
	}
	header, rows, err := paneRows(panes)
	if err != nil {
		return err
	}
	_, err = fmt.Fprintln(w, header+"\n"+strings.Join(rows, "\n"))
	return err
}

func (c commands) jumpToPane(ctx context.Context, scope scopeFilter, words []string) error {
	panes, err := scopedPanes(ctx, os.Getenv("TMUX_PANE"), scope)
	if err != nil {
		return err
	}
	if len(panes) == 0 {
		return errors.New("my tmux: no other panes found")
	}
	header, rows, err := paneRows(panes)
	if err != nil {
		return err
	}
	choices := make([]choice, len(panes))
	for i := range panes {
		choices[i] = choice{target: panes[i].target, path: panes[i].path, row: rows[i]}
	}
	index, _, err := c.pickTarget(ctx, choices, words, "Pane", "\n"+header)
	if err != nil || index < 0 {
		return err
	}
	return enter(ctx, panes[index].target)
}
