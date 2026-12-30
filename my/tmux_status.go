package main

import (
	"context"
	"path/filepath"
	"strings"

	"github.com/spf13/cobra"
)

func tmuxUpdatePaneCommand() *cobra.Command {
	return &cobra.Command{
		Use:    "update-pane pane-id",
		Hidden: true,
		Args:   cobra.ExactArgs(1),
		RunE: func(cmd *cobra.Command, args []string) error {
			return updatePaneStatus(cmd.Context(), args[0])
		},
	}
}

func updatePaneStatus(ctx context.Context, pane string) error {
	const format = "#{pane_id}\t#{" + tmuxEscapes + "pane_current_path}"
	line, err := quietOutput(ctx, "tmux", "display-message", "-p", "-t", tmuxArgument(pane), format)
	if err != nil {
		return err
	}
	const fieldCount = 2
	fields, err := tmuxFields(line, fieldCount)
	if err != nil || fields[0] != pane {
		return err
	}
	path := fields[1]
	status := paneStatus(ctx, path)
	return run(ctx, "tmux",
		"set-option", "-pt", pane, "@my_root", tmuxArgument(status.root),
		";", "set-option", "-pt", pane, "@my_repo", status.repo,
		";", "set-option", "-pt", pane, "@my_dir", tmuxArgument(status.dir),
		";", "set-option", "-pt", pane, "@my_cwd", tmuxArgument(path))
}

type tmuxPaneStatus struct {
	root, repo, dir string
}

func paneStatus(ctx context.Context, path string) tmuxPaneStatus {
	if !filepath.IsAbs(path) {
		return tmuxPaneStatus{}
	}
	tree := checkoutAt(ctx, path)
	dir := worktreeDirectory(tree.root, path)
	if filepath.IsAbs(dir) {
		return tmuxPaneStatus{}
	}
	project := goProject{main: tree.root, branch: ""}
	if tree.linked {
		projects, err := projectsForCheckouts(ctx, []gitCheckout{tree}, "")
		if err != nil {
			return tmuxPaneStatus{}
		}
		project = projects.byPath[tree.root]
		if project.main == "" {
			return tmuxPaneStatus{}
		}
	}
	if dir == "." {
		dir = ""
	}
	return tmuxPaneStatus{
		root: tree.root, repo: project.sessionName(tree.root, nil),
		dir: strings.ReplaceAll(tmuxDisplay(dir), "#", "##"),
	}
}
