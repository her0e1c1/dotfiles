package history

import (
	"context"
	"slices"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

func (c commands) repositoryHistory() *cobra.Command {
	cmd := cli.WithDefault(&cobra.Command{
		Use:   "repository [--] [query]",
		Short: "Pick a visited Git repository and change to it, or search the repositories",
		Long: "Without an action, pick another visited Git repository in fzf and change to it, like cd. " +
			"List prints the repositories. Linked worktrees are left out. Use -- before a query equal to an action name.",
		Example: "  my hr dotfiles\n  my hr list dotfiles\n  my hr -- copy",
	}, &cobra.Command{
		Use:   "cd [--] [query]",
		Short: "Pick another repository in fzf and change to it",
		RunE: func(cmd *cobra.Command, words []string) error {
			ctx := cmd.Context()
			roots, err := visitedRepositories(ctx)
			if err != nil {
				return err
			}
			selected, err := picker.One(ctx, c.pick, picker.Strings(fsutil.WithoutCurrent(roots)), picker.History("cd", words))
			if err != nil {
				return err
			}
			return shell.ChangeDirectory(ctx, selected)
		},
	}, &cobra.Command{
		Use:   "list [--] [term ...]",
		Short: "Print the repositories that contain every term, newest first",
		Args:  validTerms,
		RunE:  listRepositories,
	}, &cobra.Command{
		Use:   "copy [--] [query]",
		Short: "Pick a repository in fzf and copy its path",
		RunE: func(cmd *cobra.Command, words []string) error {
			ctx := cmd.Context()
			roots, err := visitedRepositories(ctx)
			if err != nil {
				return err
			}
			return copyPicked(ctx, c.pick, roots, words)
		},
	})
	return shell.WithDirectoryOutput(cmd, "cd")
}

func visitedRepositories(ctx context.Context) ([]string, error) {
	visits, err := readHistory(directoryPath(), false, false)
	if err != nil {
		return nil, err
	}
	return git.MainRepositoryRoots(ctx, existing(visits.keys(), true))
}

func listRepositories(cmd *cobra.Command, terms []string) error {
	roots, err := visitedRepositories(cmd.Context())
	if err != nil {
		return err
	}
	_, err = listHistory(roots, terms, "")
	return err
}

func (c commands) branchHistory() *cobra.Command {
	const allWorktrees = "Include the branches of every worktree"
	var listAll, copyAll bool
	list := &cobra.Command{
		Use:   "list [flags] [--] [term ...]",
		Short: "Print the branches that contain every term, newest first",
		Args:  validTerms,
		RunE: func(cmd *cobra.Command, terms []string) error {
			current, branches, err := visitedBranches(cmd.Context(), listAll)
			if err != nil {
				return err
			}
			_, err = listHistory(branches, terms, current)
			return err
		},
	}
	list.Flags().BoolVar(&listAll, "all", false, allWorktrees)
	copyName := &cobra.Command{
		Use:   "copy [flags] [--] [query]",
		Short: "Pick a branch in fzf and copy its name",
		RunE: func(cmd *cobra.Command, words []string) error {
			ctx := cmd.Context()
			_, branches, err := visitedBranches(ctx, copyAll)
			if err != nil {
				return err
			}
			return copyPicked(ctx, c.pick, branches, words)
		},
	}
	copyName.Flags().BoolVar(&copyAll, "all", false, allWorktrees)
	cmd := cli.WithDefault(&cobra.Command{
		Use:   "branch [--] [query]",
		Short: "Pick a recent branch of this Git repository and switch to it, or search the branches",
		Long: "Without an action, pick a recent branch in fzf and switch to it or enter its worktree, like cd. " +
			"List prints the branches. Use -- before a query equal to an action name.",
		Example: "  my hb login\n  my hb list login\n  my hb -- copy",
	}, &cobra.Command{
		Use:   "cd [--] [query]",
		Short: "Pick a branch in fzf and switch to it or enter its worktree",
		RunE: func(cmd *cobra.Command, words []string) error {
			ctx := cmd.Context()
			current, branches, err := visitedBranches(ctx, true)
			if err != nil {
				return err
			}
			branches = slices.DeleteFunc(branches, func(name string) bool { return name == current })
			selected, err := picker.One(ctx, c.pick, picker.Strings(branches), picker.History("cd", words))
			if err != nil {
				return err
			}
			return git.SwitchBranch(ctx, selected)
		},
	}, list, copyName)
	return shell.WithDirectoryOutput(cmd, "cd")
}

func visitedBranches(ctx context.Context, all bool) (string, []string, error) {
	root, err := git.Root(ctx)
	if err != nil {
		return "", nil, err
	}
	current, err := process.Output(ctx, "git", "branch", "--show-current")
	if err != nil {
		return "", nil, err
	}
	trees, err := git.ReadWorktrees(ctx)
	if err != nil {
		return "", nil, err
	}
	if !all {
		trees = slices.DeleteFunc(trees, func(tree git.Worktree) bool { return tree.Path != root })
	}
	names, err := git.RecentBranches(ctx, trees)
	if err != nil {
		return "", nil, err
	}
	if current != "" && (!all || !slices.Contains(names, current)) {
		names = slices.DeleteFunc(names, func(name string) bool { return name == current })
		names = append([]string{current}, names...)
	}
	return current, names, nil
}
