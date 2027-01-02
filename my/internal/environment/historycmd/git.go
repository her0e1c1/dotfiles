package historycmd

import (
	"context"
	"slices"

	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/navigation/worktree"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/spf13/cobra"
)

func (c commands) repositoryHistory() *cobra.Command {
	return c.browse(&cobra.Command{
		Use:   "repository [--] [query]",
		Short: "Pick a visited Git repository and change to it, or search the repositories",
		Long: "Without an action, pick another visited Git repository in fzf and change to it, like cd. " +
			"List prints the repositories. Linked worktrees are left out. Use -- before a query equal to an action name.",
		Example: "  my history repository dotfiles\n  my history repository list dotfiles\n  my history repository -- copy",
	}, source{
		entries: func(ctx context.Context, _ bool) ([]string, string, error) {
			roots, err := visitedRepositories(ctx)
			return roots, "", err
		},
		allUsage: "",
		open: &opener{
			name:   "cd",
			short:  "Pick another repository in fzf and change to it",
			others: otherDirectories,
			menu: func(words []string) *picker.Menu {
				menu := picker.History("cd", "go", words)
				menu.Preview, menu.Copy = picker.Navigation(picker.WorktreeSummary(picker.ID)), "path"
				return menu
			},
			use: c.sh.ChangeDirectory,
		},
	})
}

func visitedRepositories(ctx context.Context) ([]string, error) {
	directories, err := history.Directories()
	if err != nil {
		return nil, err
	}
	return git.MainRepositoryRoots(ctx, directories)
}

func (c commands) branchHistory() *cobra.Command {
	return c.browse(&cobra.Command{
		Use:   "branch [--] [query]",
		Short: "Pick a recent branch of this Git repository and enter or create its worktree, or search the branches",
		Long: "Without an action, pick a recent branch in fzf and enter or create its worktree, like cd. " +
			"List prints the branches. Use -- before a query equal to an action name.",
		Example: "  my history branch login\n  my history branch list login\n  my history branch -- copy",
	}, source{
		entries:  visitedBranches,
		allUsage: "Include the branches of every worktree",
		open: &opener{
			name:  "cd",
			short: "Pick a branch in fzf and enter or create its worktree",
			others: func(branches []string, current string) []string {
				return slices.DeleteFunc(branches, func(name string) bool { return name == current })
			},
			menu: func(words []string) *picker.Menu {
				menu := picker.History("cd", "go", words)
				menu.Preview, menu.Copy = picker.Navigation(picker.BranchLog(picker.ID)), "branch"
				return menu
			},
			use: func(ctx context.Context, name string) error {
				return worktree.EnterBranch(ctx, c.sh, name)
			},
		},
	})
}

func visitedBranches(ctx context.Context, all bool) ([]string, string, error) {
	root, err := git.Root(ctx)
	if err != nil {
		return nil, "", err
	}
	current, err := git.CurrentBranch(ctx)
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
