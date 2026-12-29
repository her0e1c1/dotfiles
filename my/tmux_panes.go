package main

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"slices"
	"strings"
)

type tmuxPane struct {
	target, location, window, command, path string
	project                                 goProject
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
			project: goProject{},
		})
	}
	return panes, nil
}

func tmuxPanes(ctx context.Context, omit string, here bool) ([]tmuxPane, error) {
	panes, err := readPanes(ctx, omit)
	if err != nil {
		return nil, err
	}
	paths := make([]string, len(panes))
	for i := range panes {
		paths[i] = panes[i].path
	}
	projects, err := paneProjects(ctx, unique(paths), here)
	if err != nil {
		return nil, err
	}
	for i := range panes {
		panes[i].project = projects[panes[i].path]
	}
	if here {
		panes = slices.DeleteFunc(panes, func(p tmuxPane) bool { return p.project.main == "" })
	}
	return panes, nil
}

func paneProjects(ctx context.Context, paths []string, here bool) (map[string]goProject, error) {
	roots, err := readGitInOrder(ctx, paths, func(path string) (string, error) {
		root, gitErr := quietOutput(ctx, "git", "-C", path, "rev-parse", "--show-toplevel")
		if gitErr != nil {
			root = ""
		}
		return root, nil
	})
	if err != nil {
		return nil, err
	}
	search := unique(roots)
	if here {
		root, gitErr := quietOutput(ctx, "git", "rev-parse", "--show-toplevel")
		if gitErr != nil {
			return nil, errors.New("my tmux go --here: run inside a Git worktree")
		}
		search = []string{root}
	}
	projects, err := projectsForRoots(ctx, search, "")
	if err != nil {
		return nil, err
	}
	result := make(map[string]goProject, len(paths))
	for i, path := range paths {
		result[path] = projects.byPath[roots[i]]
	}
	return result, nil
}

func (p *tmuxPane) row() string {
	name, branch := "-", "-"
	if p.project.main != "" {
		name = filepath.Base(p.project.main)
		branch = cmp.Or(p.project.branch, "(detached)")
	}
	line := fmt.Sprintf("%-14s %-18s %-12s %-16s %-12s %s", name, branch, p.command, p.location, p.window, p.path)
	return tmuxDisplay(line)
}

func jumpToPane(ctx context.Context, here bool, words []string) error {
	panes, err := tmuxPanes(ctx, os.Getenv("TMUX_PANE"), here)
	if err != nil {
		return err
	}
	if len(panes) == 0 {
		return errors.New("my tmux: no other panes found")
	}
	choices := make([]tmuxChoice, len(panes))
	for i := range panes {
		choices[i] = tmuxChoice{target: panes[i].target, path: panes[i].path, row: panes[i].row()}
	}
	index, err := pickTmuxTarget(ctx, choices, words, "Pane", "")
	if err != nil || index < 0 {
		return err
	}
	return enterTmux(ctx, panes[index].target)
}
