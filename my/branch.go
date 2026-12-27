package main

import (
	"context"
	"errors"
	"strings"

	"github.com/spf13/cobra"
)

func branchCommand() *cobra.Command {
	list := &cobra.Command{
		Use:   "list",
		Short: "Show local branches by latest commit, with upstream status and worktree paths (* marks current)",
		Args:  cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error {
			const format = "%(HEAD) %(refname:lstrip=2)%09%(committerdate:short)%09" +
				"%(upstream:short) %(upstream:track)%09%(worktreepath)"
			return run(cmd.Context(), "git", "for-each-ref", "--sort=-committerdate", "--format="+format, "refs/heads")
		},
	}
	cmd := &cobra.Command{
		Use:     "branch",
		Aliases: []string{"b", "br"},
		Short:   "List and switch local branches, or clean up local and origin branches",
		Args:    cobra.NoArgs,
		RunE:    list.RunE,
	}
	cmd.AddCommand(list, branchSwitchCommand(), &cobra.Command{
		Use:   "default",
		Short: "Switch to the local branch named by origin/HEAD or enter its worktree",
		Args:  cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error {
			name, err := defaultBranch(cmd.Context())
			if err != nil {
				return err
			}
			return switchBranch(cmd.Context(), name)
		},
	}, branchCleanCommand(), branchCleanRemoteCommand())
	return cmd
}

func branchSwitchCommand() *cobra.Command {
	return &cobra.Command{
		Use:   "switch [name]",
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
				return switchBranch(ctx, args[0])
			}
			names, err := branchChoices(ctx, "")
			if err != nil {
				return err
			}
			if len(names) == 0 {
				return errors.New("no other local branches")
			}
			selected, err := pick(ctx, names, "branch switch", nil, "--no-multi")
			if err != nil {
				return err
			}
			return switchBranch(ctx, selected[0])
		},
	}
}

func branchChoices(ctx context.Context, prefix string) ([]string, error) {
	const format = "%(HEAD)%(refname:lstrip=2)"
	refs, err := output(ctx, "git", "for-each-ref", "--sort=-committerdate", "--format="+format, "refs/heads")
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
	ref, err := quietOutput(ctx, "git", "symbolic-ref", "refs/remotes/origin/HEAD")
	name, ok := strings.CutPrefix(ref, "refs/remotes/origin/")
	if err != nil || !ok || !hasRef(ctx, ref) {
		return "", errors.New("cannot determine origin's default branch. " +
			"Run 'git remote set-head origin --auto' to set origin/HEAD")
	}
	return name, nil
}
