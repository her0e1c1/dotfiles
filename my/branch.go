package main

import (
	"errors"
	"strings"

	"github.com/spf13/cobra"
)

func branchCommand() *cobra.Command {
	list := &cobra.Command{
		Use:   "list",
		Short: "Show local branches by latest commit, with upstream status and worktree paths (* marks current)",
		Args:  cobra.NoArgs,
		RunE: func(_ *cobra.Command, _ []string) error {
			const format = "%(HEAD) %(refname:lstrip=2)%09%(committerdate:short)%09" +
				"%(upstream:short) %(upstream:track)%09%(worktreepath)"
			return run("git", "for-each-ref", "--sort=-committerdate", "--format="+format, "refs/heads")
		},
	}
	cmd := &cobra.Command{
		Use:     "branch",
		Aliases: []string{"br"},
		Short:   "List, switch and clean local Git branches (br)",
		Args:    cobra.NoArgs,
		RunE:    list.RunE,
	}
	cmd.AddCommand(list, branchSwitchCommand(), &cobra.Command{
		Use:   "default",
		Short: "Switch to the local branch named by origin/HEAD or enter its worktree",
		Args:  cobra.NoArgs,
		RunE: func(_ *cobra.Command, _ []string) error {
			name, err := defaultBranch()
			if err != nil {
				return err
			}
			return switchBranch(name)
		},
	}, branchCleanCommand())
	return cmd
}

func branchSwitchCommand() *cobra.Command {
	return &cobra.Command{
		Use:   "switch [name]",
		Short: "Switch to a local branch or enter its worktree (pick in fzf without a name)",
		Args:  cobra.MaximumNArgs(1),
		ValidArgsFunction: func(_ *cobra.Command, args []string, prefix string) ([]string, cobra.ShellCompDirective) {
			if len(args) != 0 {
				return nil, cobra.ShellCompDirectiveNoFileComp
			}
			names, err := branchChoices(prefix)
			if err != nil {
				return nil, cobra.ShellCompDirectiveError
			}
			return names, cobra.ShellCompDirectiveNoFileComp
		},
		RunE: func(_ *cobra.Command, args []string) error {
			if len(args) == 1 {
				return switchBranch(args[0])
			}
			names, err := branchChoices("")
			if err != nil {
				return err
			}
			if len(names) == 0 {
				return errors.New("no other local branches")
			}
			selected, err := pick(names, "branch switch", nil, "--no-multi")
			if err != nil {
				return err
			}
			return switchBranch(selected[0])
		},
	}
}

func branchChoices(prefix string) ([]string, error) {
	const format = "%(HEAD)%(refname:lstrip=2)"
	refs, err := output("git", "for-each-ref", "--sort=-committerdate", "--format="+format, "refs/heads")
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

func defaultBranch() (string, error) {
	ref, err := quietOutput("git", "symbolic-ref", "refs/remotes/origin/HEAD")
	name, ok := strings.CutPrefix(ref, "refs/remotes/origin/")
	if err != nil || !ok || !hasRef(ref) {
		return "", errors.New("cannot determine origin's default branch. " +
			"Run 'git remote set-head origin --auto' to set origin/HEAD")
	}
	return name, nil
}
