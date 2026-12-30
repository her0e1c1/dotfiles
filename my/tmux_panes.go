package main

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
)

type tmuxPane struct {
	target, location, window, command, path, root string
	project                                       goProject
}

const paneFormat = "#{session_id}:#{window_id}.#{pane_id}\t" +
	"#{" + tmuxEscapes + "session_name}:#{window_index}.#{pane_index}\t" +
	"#{" + tmuxEscapes + "window_name}\t" +
	"#{" + tmuxEscapes + "pane_current_command}\t" +
	"#{" + tmuxEscapes + "pane_current_path}"

func readPanes(ctx context.Context, omit string) ([]tmuxPane, error) {
	data, err := output(ctx, "tmux", "list-panes", "-a", "-F", paneFormat)
	if err != nil {
		return nil, err
	}
	var panes []tmuxPane
	for line := range strings.SplitSeq(data, "\n") {
		const fieldCount = 5
		fields, err := tmuxFields(line, fieldCount)
		if err != nil {
			return nil, err
		}
		if strings.HasSuffix(fields[0], "."+omit) {
			continue
		}
		panes = append(panes, tmuxPane{
			target: fields[0], location: fields[1], window: fields[2], command: fields[3], path: fields[4],
			root: "", project: goProject{},
		})
	}
	return panes, nil
}

func tmuxPanes(ctx context.Context, omit string, scope tmuxScope) ([]tmuxPane, error) {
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
	panes = slices.DeleteFunc(panes, func(p tmuxPane) bool {
		_, included := checkouts[p.path]
		return !included
	})
	projects, err := projectsForCheckouts(ctx, slices.Collect(maps.Values(checkouts)), "")
	if err != nil {
		return nil, err
	}
	for i := range panes {
		panes[i].root = checkouts[panes[i].path].root
		panes[i].project = projects.byPath[panes[i].root]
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

func tmuxPaneRows(panes []tmuxPane) (string, []string, error) {
	var table strings.Builder
	const padding = 2
	writer := tabwriter.NewWriter(&table, 0, 0, padding, ' ', 0)
	if _, err := fmt.Fprintln(writer, "REPO\tBRANCH\tCOMMAND\tLOCATION\tWINDOW\tDIR"); err != nil {
		return "", nil, err
	}
	for i := range panes {
		p := &panes[i]
		name, branch := "-", "-"
		if p.project.main != "" {
			name = filepath.Base(p.project.main)
			branch = cmp.Or(p.project.branch, "(detached)")
		}
		dir := worktreeDirectory(p.root, p.path)
		if _, err := fmt.Fprintf(writer, "%s\t%s\t%s\t%s\t%s\t%s\n",
			tmuxDisplay(name), tmuxDisplay(branch), tmuxDisplay(p.command),
			tmuxDisplay(p.location), tmuxDisplay(p.window), tmuxDisplay(dir)); err != nil {
			return "", nil, err
		}
	}
	if err := writer.Flush(); err != nil {
		return "", nil, err
	}
	lines := strings.Split(strings.TrimSuffix(table.String(), "\n"), "\n")
	return lines[0], lines[1:], nil
}

func listTmuxPanes(ctx context.Context, w io.Writer) error {
	panes, err := tmuxPanes(ctx, "", tmuxScope{})
	if err != nil {
		return err
	}
	header, rows, err := tmuxPaneRows(panes)
	if err != nil {
		return err
	}
	_, err = fmt.Fprintln(w, header+"\n"+strings.Join(rows, "\n"))
	return err
}

func jumpToPane(ctx context.Context, scope tmuxScope, words []string) error {
	panes, err := tmuxPanes(ctx, os.Getenv("TMUX_PANE"), scope)
	if err != nil {
		return err
	}
	if len(panes) == 0 {
		return errors.New("my tmux: no other panes found")
	}
	header, rows, err := tmuxPaneRows(panes)
	if err != nil {
		return err
	}
	choices := make([]tmuxChoice, len(panes))
	for i := range panes {
		choices[i] = tmuxChoice{target: panes[i].target, path: panes[i].path, row: rows[i]}
	}
	index, err := pickTmuxTarget(ctx, choices, words, "Pane", "\n"+header)
	if err != nil || index < 0 {
		return err
	}
	return enterTmux(ctx, panes[index].target)
}
