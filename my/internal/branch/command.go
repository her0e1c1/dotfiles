package branch

import (
	"context"
	"errors"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

func Command(pick picker.Picker, sh shell.Session) *cobra.Command {
	list := &cobra.Command{
		Use:   cli.ListAction,
		Short: "Show local branches by latest commit, with upstream status and worktree paths (* marks current)",
		Args:  cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error {
			const format = "%(HEAD) %(refname:lstrip=2)%09%(committerdate:short)%09" +
				"%(upstream:short) %(upstream:track)%09%(worktreepath)"
			return process.Run(cmd.Context(), "git", "for-each-ref", "--sort=-committerdate", "--format="+format, "refs/heads")
		},
	}
	cmd := cli.WithDefault(&cobra.Command{
		Use:     "branch [--] [name]",
		Aliases: []string{"b", "br"},
		Short:   "Switch to a local branch, or list and purge branches",
		Long: "Without an action, switch to the named local branch or enter its worktree, like cd. " +
			"Without a name, pick the branch in fzf. List prints the branches. " +
			"Use -- before a name equal to an action name.",
		Example: "  my b\n  my b feat/login\n  my b list\n  my b -- purge",
	}, cdCommand(pick, sh), list, &cobra.Command{
		Use:   "default",
		Short: "Switch to the local branch named by origin/HEAD or enter its worktree",
		Args:  cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error {
			name, err := defaultBranch(cmd.Context())
			if err != nil {
				return err
			}
			return git.SwitchBranch(cmd.Context(), sh, name)
		},
	}, purgeCommand())
	return shell.WithDirectoryOutput(cmd, "cd", "default")
}

func cdCommand(pick picker.Picker, sh shell.Session) *cobra.Command {
	return &cobra.Command{
		Use:   "cd [name]",
		Short: "Switch to a local branch or enter its worktree (pick in fzf without a name)",
		Args:  cobra.MaximumNArgs(1),
		ValidArgsFunction: func(cmd *cobra.Command, args []string, prefix string) ([]string, cobra.ShellCompDirective) {
			if len(args) != 0 {
				return nil, cobra.ShellCompDirectiveNoFileComp
			}
			names, err := branchChoices(cmd.Context(), prefix)
			if err != nil {
				return nil, cobra.ShellCompDirectiveError
			}
			return names, cobra.ShellCompDirectiveNoFileComp
		},
		RunE: func(cmd *cobra.Command, args []string) error {
			ctx := cmd.Context()
			if len(args) == 1 {
				return git.SwitchBranch(ctx, sh, args[0])
			}
			names, err := branchChoices(ctx, "")
			if err != nil {
				return err
			}
			if len(names) == 0 {
				return errors.New("no other local branches")
			}
			selected, err := pick.One(ctx, names, picker.History("branch cd", nil))
			if err != nil {
				return err
			}
			return git.SwitchBranch(ctx, sh, selected)
		},
	}
}

func branchChoices(ctx context.Context, prefix string) ([]string, error) {
	const format = "%(HEAD)%(refname:lstrip=2)"
	refs, err := process.Output(ctx, "git", "for-each-ref", "--sort=-committerdate", "--format="+format, "refs/heads")
	if err != nil {
		return nil, err
	}
	var names []string
	for line := range strings.SplitSeq(refs, "\n") {
		if name, ok := strings.CutPrefix(line, " "); ok && strings.HasPrefix(name, prefix) {
			names = append(names, name)
		}
	}
	return names, nil
}

func defaultBranch(ctx context.Context) (string, error) {
	ref, err := process.QuietOutput(ctx, "git", "symbolic-ref", "refs/remotes/origin/HEAD")
	name, ok := strings.CutPrefix(ref, "refs/remotes/origin/")
	if err != nil || !ok || !git.HasRef(ctx, ref) {
		return "", errors.New("cannot determine origin's default branch. " +
			"Run 'git remote set-head origin --auto' to set origin/HEAD")
	}
	return name, nil
}
