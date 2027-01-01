package history

import (
	"context"
	"slices"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

func (c commands) repositoryHistory() *cobra.Command {
	return c.browse(&cobra.Command{
		Use:   "repository [--] [query]",
		Short: "Pick a visited Git repository and change to it, or search the repositories",
		Long: "Without an action, pick another visited Git repository in fzf and change to it, like cd. " +
			"List prints the repositories. Linked worktrees are left out. Use -- before a query equal to an action name.",
		Example: "  my hr dotfiles\n  my hr list dotfiles\n  my hr -- copy",
	}, source{
		entries: func(ctx context.Context, _ bool) ([]string, string, error) {
			roots, err := visitedRepositories(ctx)
			return roots, "", err
		},
		allUsage: "",
		open: &opener{
			name:  "cd",
			short: "Pick another repository in fzf and change to it",
			choices: func(ctx context.Context) ([]string, error) {
				roots, err := visitedRepositories(ctx)
				return fsutil.WithoutCurrent(roots), err
			},
			menu: func(words []string) *picker.Menu { return picker.History("cd", words) },
			use:  c.sh.ChangeDirectory,
		},
	})
}

func visitedRepositories(ctx context.Context) ([]string, error) {
	visits, err := readHistory(directoryPath(), false, false)
	if err != nil {
		return nil, err
	}
	return git.MainRepositoryRoots(ctx, existing(visits.keys(), true))
}

func (c commands) branchHistory() *cobra.Command {
	return c.browse(&cobra.Command{
		Use:   "branch [--] [query]",
		Short: "Pick a recent branch of this Git repository and switch to it, or search the branches",
		Long: "Without an action, pick a recent branch in fzf and switch to it or enter its worktree, like cd. " +
			"List prints the branches. Use -- before a query equal to an action name.",
		Example: "  my hb login\n  my hb list login\n  my hb -- copy",
	}, source{
		entries:  visitedBranches,
		allUsage: "Include the branches of every worktree",
		open: &opener{
			name:  "cd",
			short: "Pick a branch in fzf and switch to it or enter its worktree",
			choices: func(ctx context.Context) ([]string, error) {
				branches, current, err := visitedBranches(ctx, true)
				return slices.DeleteFunc(branches, func(name string) bool { return name == current }), err
			},
			menu: func(words []string) *picker.Menu { return picker.History("cd", words) },
			use: func(ctx context.Context, name string) error {
				return git.SwitchBranch(ctx, c.sh, name)
			},
		},
	})
}

func visitedBranches(ctx context.Context, all bool) ([]string, string, error) {
	root, err := git.Root(ctx)
	if err != nil {
		return nil, "", err
	}
	current, err := process.Output(ctx, "git", "branch", "--show-current")
	if err != nil {
		return nil, "", err
	}
	trees, err := git.ReadWorktrees(ctx)
	if err != nil {
		return nil, "", err
	}
	if !all {
		trees = slices.DeleteFunc(trees, func(tree git.Worktree) bool { return tree.Path != root })
	}
	names, err := git.RecentBranches(ctx, trees)
	if err != nil {
		return nil, "", err
	}
	if current != "" && (!all || !slices.Contains(names, current)) {
		names = slices.DeleteFunc(names, func(name string) bool { return name == current })
		names = append([]string{current}, names...)
	}
	return names, current, nil
}
