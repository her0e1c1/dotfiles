package tmux

import (
	"context"
	"path/filepath"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

func updatePaneCommand() *cobra.Command {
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
	const format = "#{pane_id}\t#{" + escapes + "pane_current_path}"
	line, err := process.QuietOutput(ctx, "tmux", "display-message", "-p", "-t", argument(pane), format)
	if err != nil {
		return err
	}
	const fieldCount = 2
	fields, err := splitFields(line, fieldCount)
	if err != nil || fields[0] != pane {
		return err
	}
	path := fields[1]
	status := paneStatus(ctx, path)
	return process.Run(ctx, "tmux",
		"set-option", "-pt", pane, "@my_root", argument(status.root),
		";", "set-option", "-pt", pane, "@my_repo", status.repo,
		";", "set-option", "-pt", pane, "@my_dir", argument(status.dir),
		";", "set-option", "-pt", pane, "@my_cwd", argument(path))
}

type status struct {
	root, repo, dir string
}

func paneStatus(ctx context.Context, path string) status {
	if !filepath.IsAbs(path) {
		return status{}
	}
	tree := git.CheckoutAt(ctx, path)
	dir := worktreeDirectory(tree.Root, path)
	if filepath.IsAbs(dir) {
		return status{}
	}
	project := git.Project{Main: tree.Root, Branch: ""}
	if tree.Linked {
		projects, err := git.ProjectsForCheckouts(ctx, []git.Checkout{tree}, "")
		if err != nil {
			return status{}
		}
		project = projects.ByPath[tree.Root]
		if project.Main == "" {
			return status{}
		}
	}
	if dir == "." {
		dir = ""
	}
	return status{
		root: tree.Root, repo: sessionName(project, tree.Root, nil),
		dir: strings.ReplaceAll(display(dir), "#", "##"),
	}
}
