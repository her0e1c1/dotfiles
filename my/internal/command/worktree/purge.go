package worktree

import (
	"context"
	"errors"
	"fmt"
	"strconv"
	"time"

	"github.com/samber/lo"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/github"
	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"github.com/spf13/cobra"
)

type purgeOptions struct {
	weeksText             string
	weeks                 int64
	yes, remote, branches bool
}

func (o *purgeOptions) validate(cmd *cobra.Command, args []string) error {
	if err := cobra.NoArgs(cmd, args); err != nil {
		return err
	}
	if !o.branches && cmd.Flags().Changed("weeks") {
		return errors.New("--weeks requires --branches")
	}
	if !o.branches && !o.remote && o.yes {
		return errors.New("--yes requires --branches or --remote")
	}
	var err error
	o.weeks, err = strconv.ParseInt(o.weeksText, 10, 32)
	if err != nil || o.weeksText[0] < '1' {
		return errors.New("--weeks must be a positive integer")
	}
	return nil
}

func purgeCommand() *cobra.Command {
	var opts purgeOptions
	cmd := &cobra.Command{
		Use:   cli.PurgeAction,
		Short: "Remove secondary worktrees, stale local branches or closed PR branches",
		Long: `By default, confirm and remove secondary worktrees, keeping their branches.
This discards local changes, untracked and ignored files, even in detached worktrees.
Skip the main and current worktrees, locked or unavailable worktrees, and
worktrees that contain another worktree.

With --branches, remove stale branches and worktrees instead.
Fetch and prune remote-tracking refs, prune stale worktree records
and set origin/HEAD to origin's default branch.

List local branches and detached worktrees whose last commit and latest
entries in the branch and worktree HEAD reflogs are all at least N weeks
old. With no reflog, only the commit date counts.

Keep the current and main checkouts, locked worktrees,
worktrees that contain another worktree, origin's default branch and the
heads and bases of open GitHub pull requests.

After one confirmation, delete matching branches even if unmerged and remove
matching worktrees including uncommitted changes and untracked files.
Use --yes to skip the confirmation.

With --remote, delete origin branches of your closed pull requests instead.
Check your 1,000 most recent closed PRs in origin's push repository and list
each branch that still points at its PR head. Keep the default branch, forks
and every head or base of an open PR. Stop if the open PR list reaches 1,000
or a push fails.`,
		Args: opts.validate,
		RunE: func(cmd *cobra.Command, _ []string) error {
			if opts.remote {
				return purgeRemoteBranches(cmd.Context(), opts.yes)
			}
			if !opts.branches {
				return onWorktrees(cmd.Context(), purgeWorktrees)
			}
			return purgeBranches(cmd.Context(), time.Now().Unix()-opts.weeks*7*24*60*60, opts.yes)
		},
	}
	cmd.Flags().BoolVar(&opts.branches, "branches", false, "Delete stale local branches and worktrees")
	cmd.Flags().StringVar(&opts.weeksText, "weeks", "1", "Require at least `N` weeks of inactivity")
	cmd.Flags().BoolVarP(&opts.yes, "yes", "y", false, "Delete all matches without asking")
	cmd.Flags().BoolVar(&opts.remote, "remote", false, "Delete origin branches of your closed GitHub pull requests")
	cmd.MarkFlagsMutuallyExclusive("remote", "branches")
	return cmd
}

func purgeBranches(ctx context.Context, cutoff int64, yes bool) error {
	current, err := git.Root(ctx)
	if err != nil {
		return err
	}
	if !process.HasCommand("gh") {
		return errors.New("my worktree purge: gh is required to check open pull requests")
	}
	err = pruneStaleRecords(ctx)
	if err != nil {
		return err
	}
	keep, err := protectedBranches(ctx)
	if err != nil {
		return err
	}
	targets, err := staleBranches(ctx, current, keep, cutoff)
	if err != nil {
		return err
	}
	if !yes {
		ok, err := confirmMatches(lo.Map(targets, func(target purgeTarget, _ int) string { return target.row() }),
			"local branch(es) or worktree(s)",
			"Unmerged commits, local changes and untracked files will be lost.\nDelete these? [y/N] ")
		if err != nil || !ok {
			return err
		}
	}
	return removeTargets(ctx, targets, current)
}

type purgeTarget struct {
	git.Worktree

	date string
}

func confirmMatches(rows []string, noun, prompt string) (bool, error) {
	for _, row := range rows {
		if _, err := fmt.Println(row); err != nil {
			return false, err
		}
	}
	if _, err := fmt.Printf("%d %s matched.\n", len(rows), noun); err != nil || len(rows) == 0 {
		return false, err
	}
	return process.Confirm(prompt)
}

func (target purgeTarget) row() string {
	name := target.Branch
	if name == "" {
		name = "(detached)"
	}
	row := name + "\t" + target.date
	if target.Path != "" {
		row += "\tworktree: " + target.Path
	}
	return row
}

func removeTargets(ctx context.Context, targets []purgeTarget, current string) error {
	if len(targets) == 0 {
		_, err := fmt.Println("No local branches or worktrees matched.")
		return err
	}
	return process.Each(ctx, targets, func(target purgeTarget) error {
		return target.remove(ctx, current)
	})
}

func pruneStaleRecords(ctx context.Context) error {
	if err := git.FetchAllPrune(ctx); err != nil {
		return err
	}
	return git.PruneWorktrees(ctx)
}

func protectedBranches(ctx context.Context) (map[string]bool, error) {
	if err := git.UpdateOriginHead(ctx); err != nil {
		return nil, fmt.Errorf("my worktree purge: failed to update origin/HEAD: %w", err)
	}
	base, err := defaultBranch(ctx)
	if err != nil {
		return nil, err
	}
	open, err := github.Checkout().PullRequests(ctx, github.ListOpen, "headRefName,baseRefName", github.PullRequestLimit)
	if err != nil {
		return nil, fmt.Errorf("my worktree purge: failed to retrieve open pull requests: %w", err)
	}
	keep, err := branchesToKeep(base, open)
	if err != nil {
		return nil, fmt.Errorf("my worktree purge: %w", err)
	}
	return keep, nil
}

func staleBranches(ctx context.Context, current string, keep map[string]bool, cutoff int64) ([]purgeTarget, error) {
	trees, err := git.ReadWorktrees(ctx)
	if err != nil {
		return nil, err
	}
	checkedOut, detached := splitWorktrees(ctx, trees, current, keep)
	branches, err := staleLocalBranches(ctx, checkedOut, keep, cutoff)
	if err != nil {
		return nil, err
	}
	heads, err := staleDetached(ctx, detached, cutoff)
	if err != nil {
		return nil, err
	}
	return append(branches, heads...), nil
}

func splitWorktrees(
	ctx context.Context, trees []git.Worktree, current string, keep map[string]bool,
) (map[string]string, []git.Worktree) {
	checkedOut := make(map[string]string)
	var detached []git.Worktree
	for _, tree := range trees {
		if !git.Removable(ctx, tree, trees, current) {
			keep[tree.Branch] = true
		} else if tree.Branch == "" {
			detached = append(detached, tree)
		} else if _, exists := checkedOut[tree.Branch]; exists {
			keep[tree.Branch] = true
		} else {
			checkedOut[tree.Branch] = tree.Path
		}
	}
	return checkedOut, detached
}

func staleLocalBranches(
	ctx context.Context, checkedOut map[string]string, keep map[string]bool, cutoff int64,
) ([]purgeTarget, error) {
	tips, err := git.BranchTipsOldestFirst(ctx)
	if err != nil {
		return nil, err
	}
	var targets []purgeTarget
	for _, tip := range tips {
		if keep[tip.Name] {
			continue
		}
		tree := git.Worktree{
			Path: checkedOut[tip.Name], Branch: tip.Name, Head: tip.Head,
			Locked: false, Unavailable: false,
		}
		old, err := stale(ctx, tree, tip.Committed.Unix, cutoff)
		if err != nil {
			return nil, err
		}
		if old {
			targets = append(targets, purgeTarget{tree, tip.Committed.Short})
		}
	}
	return targets, nil
}

func staleDetached(ctx context.Context, detached []git.Worktree, cutoff int64) ([]purgeTarget, error) {
	var targets []purgeTarget
	for _, tree := range detached {
		committed, err := git.CommitTimeOf(ctx, tree.Head)
		if err != nil {
			return nil, err
		}
		old, err := stale(ctx, tree, committed.Unix, cutoff)
		if err != nil {
			return nil, err
		}
		if old {
			targets = append(targets, purgeTarget{tree, committed.Short})
		}
	}
	return targets, nil
}

func stale(ctx context.Context, tree git.Worktree, committed, cutoff int64) (bool, error) {
	if committed > cutoff {
		return false, nil
	}
	if tree.Branch != "" {
		moved, ok, err := git.LastBranchMove(ctx, tree.Branch)
		if err != nil || ok && moved > cutoff {
			return false, err
		}
	}
	if tree.Path == "" {
		return true, nil
	}
	moved, ok, err := git.LastHeadMove(ctx, tree.Path)
	return err == nil && (!ok || moved <= cutoff), err
}

func (target purgeTarget) remove(ctx context.Context, current string) error {
	if target.Path != "" {
		checkout, err := git.QuietCheckedOutAt(ctx, target.Path)
		if err != nil || checkout.Head != target.Head || checkout.Branch != target.Branch {
			return fmt.Errorf("my worktree purge: worktree changed, refusing to remove %q", target.Path)
		}
		if err := git.RemoveWorktree(ctx, target.Worktree, current, true); err != nil {
			return err
		}
	}
	if target.Branch == "" {
		return nil
	}
	head, err := git.QuietBranchHead(ctx, target.Branch)
	if err != nil || head != target.Head {
		return fmt.Errorf("my worktree purge: branch changed, refusing to delete %q", target.Branch)
	}
	return git.ForceDeleteBranch(ctx, target.Branch)
}
