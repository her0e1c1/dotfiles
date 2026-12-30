package branch

import (
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"strconv"
	"strings"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

func purgeCommand() *cobra.Command {
	var weeksText string
	var weeks int64
	var yes, remote bool
	cmd := &cobra.Command{
		Use:   cli.PurgeAction,
		Short: "Remove stale branches and worktrees after a confirmation, including unmerged or uncommitted work",
		Long: `Fetch and prune remote-tracking refs, prune stale worktree records
and set origin/HEAD to origin's default branch.

List local branches and detached worktrees whose last commit and latest
entries in the branch and worktree HEAD reflogs are all at least N weeks
old. With no reflog, only the commit date counts.

Keep the current and main checkouts, locked worktrees,
worktrees that contain another worktree, origin's default branch and the
heads and bases of open GitHub pull requests.

After one confirmation, delete matching branches even if unmerged and remove
matching worktrees including uncommitted changes and untracked files.
Use -y to skip the confirmation.

With --remote, delete origin branches of your closed pull requests instead.
Check your 1,000 most recent closed PRs in origin's push repository and list
each branch that still points at its PR head. Keep the default branch, forks
and every head or base of an open PR. Stop if the open PR list reaches 1,000
or a push fails.`,
		Args: func(cmd *cobra.Command, args []string) error {
			if err := cobra.NoArgs(cmd, args); err != nil {
				return err
			}
			var err error
			weeks, err = strconv.ParseInt(weeksText, 10, 32)
			if err != nil || weeksText[0] < '1' {
				return errors.New("--weeks must be a positive integer")
			}
			return nil
		},
		RunE: func(cmd *cobra.Command, _ []string) error {
			if remote {
				return purgeRemoteBranches(cmd.Context(), yes)
			}
			return purgeBranches(cmd.Context(), time.Now().Unix()-weeks*7*24*60*60, yes)
		},
	}
	cmd.Flags().StringVarP(&weeksText, "weeks", "w", "1", "Require at least `N` weeks of inactivity")
	cmd.Flags().BoolVarP(&yes, "yes", "y", false, "Delete all matches without asking")
	cmd.Flags().BoolVarP(&remote, "remote", "r", false, "Delete origin branches of your closed GitHub pull requests")
	cmd.MarkFlagsMutuallyExclusive("remote", "weeks")
	return cmd
}

func purgeBranches(ctx context.Context, cutoff int64, yes bool) error {
	current, err := process.Output(ctx, "git", "rev-parse", "--show-toplevel")
	if err != nil {
		return err
	}
	if !process.HasCommand("gh") {
		return errors.New("my branch purge: gh is required to check open pull requests")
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
		ok, err := confirmTargets(targets)
		if err != nil || !ok {
			return err
		}
	}
	return removeTargets(ctx, targets)
}

type purgeTarget struct {
	git.Worktree

	date string
}

func confirmTargets(targets []purgeTarget) (bool, error) {
	for _, target := range targets {
		if _, err := fmt.Println(target.row()); err != nil {
			return false, err
		}
	}
	_, err := fmt.Printf("%d local branch(es) or worktree(s) matched.\n", len(targets))
	if err != nil || len(targets) == 0 {
		return false, err
	}
	return process.Confirm("Unmerged commits, local changes and untracked files will be lost.\nDelete these? [y/N] ")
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

func removeTargets(ctx context.Context, targets []purgeTarget) error {
	if len(targets) == 0 {
		_, err := fmt.Println("No local branches or worktrees matched.")
		return err
	}
	var failed error
	for _, target := range targets {
		if err := ctx.Err(); err != nil {
			return err
		}
		if err := target.remove(ctx); err != nil {
			process.Report(err)
			failed = process.ErrFailed
		}
	}
	return failed
}

func pruneStaleRecords(ctx context.Context) error {
	if err := process.Run(ctx, "git", "fetch", "--all", "--prune"); err != nil {
		return err
	}
	return process.Run(ctx, "git", "worktree", "prune")
}

func protectedBranches(ctx context.Context) (map[string]bool, error) {
	if _, err := process.Output(ctx, "git", "remote", "set-head", "origin", "--auto"); err != nil {
		return nil, fmt.Errorf("my branch purge: failed to update origin/HEAD: %w", err)
	}
	base, err := defaultBranch(ctx)
	if err != nil {
		return nil, err
	}
	data, err := process.Output(ctx, "env", "-u", "GH_REPO", "gh", "pr", "list", "--state", "open",
		"--limit", strconv.Itoa(git.PullRequestLimit), "--json", "headRefName,baseRefName")
	if err != nil {
		return nil, fmt.Errorf("my branch purge: failed to retrieve open pull requests: %w", err)
	}
	var open []pullRequest
	if err = json.Unmarshal([]byte(data), &open); err != nil {
		return nil, fmt.Errorf("my branch purge: cannot read the open pull request list: %w", err)
	}
	if open == nil {
		return nil, errors.New("my branch purge: missing open pull request list")
	}
	keep, err := branchesToKeep(base, open)
	if err != nil {
		return nil, fmt.Errorf("my branch purge: %w", err)
	}
	return keep, nil
}

func staleBranches(ctx context.Context, current string, keep map[string]bool, cutoff int64) ([]purgeTarget, error) {
	trees, err := git.ReadWorktrees(ctx)
	if err != nil {
		return nil, err
	}
	checkedOut, detached := splitWorktrees(trees, current, keep)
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

func splitWorktrees(trees []git.Worktree, current string, keep map[string]bool) (map[string]string, []git.Worktree) {
	checkedOut := make(map[string]string)
	var detached []git.Worktree
	for i, tree := range trees {
		if i == 0 || fsutil.SameDirectory(tree.Path, current) || tree.Locked || tree.Unavailable ||
			git.ContainsWorktree(tree.Path, trees) {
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
	const format = "%(refname:lstrip=2)%09%(objectname)%09%(committerdate:unix)%09%(committerdate:short)"
	const fieldCount = 4
	refs, err := process.Output(ctx, "git", "for-each-ref", "--sort=committerdate", "--format="+format, "refs/heads")
	if err != nil {
		return nil, err
	}
	var targets []purgeTarget
	for row := range strings.SplitSeq(refs, "\n") {
		if row == "" {
			continue
		}
		fields := strings.Split(row, "\t")
		if len(fields) != fieldCount {
			return nil, fmt.Errorf("invalid local branch record %q", row)
		}
		name := fields[0]
		if keep[name] {
			continue
		}
		tree := git.Worktree{
			Path: checkedOut[name], Branch: name, Head: fields[1],
			Locked: false, Unavailable: false,
		}
		old, err := stale(ctx, tree, fields[2], cutoff)
		if err != nil {
			return nil, err
		}
		if old {
			targets = append(targets, purgeTarget{tree, fields[3]})
		}
	}
	return targets, nil
}

func staleDetached(ctx context.Context, detached []git.Worktree, cutoff int64) ([]purgeTarget, error) {
	var targets []purgeTarget
	for _, tree := range detached {
		dates, err := process.Output(ctx, "git", "show", "-s", "--no-show-signature", "--format=%ct%x09%cs", tree.Head, "--")
		if err != nil {
			return nil, err
		}
		committed, date, _ := strings.Cut(dates, "\t")
		old, err := stale(ctx, tree, committed, cutoff)
		if err != nil {
			return nil, err
		}
		if old {
			targets = append(targets, purgeTarget{tree, date})
		}
	}
	return targets, nil
}

func stale(ctx context.Context, tree git.Worktree, committed string, cutoff int64) (bool, error) {
	timestamp, err := strconv.ParseInt(committed, 10, 64)
	if err != nil || timestamp > cutoff {
		return false, err
	}
	if tree.Branch != "" {
		old, err := staleRef(ctx, ".", "refs/heads/"+tree.Branch, cutoff)
		if err != nil || !old {
			return false, err
		}
	}
	if tree.Path == "" {
		return true, nil
	}
	return staleRef(ctx, tree.Path, "HEAD", cutoff)
}

func staleRef(ctx context.Context, dir, ref string, cutoff int64) (bool, error) {
	entry, err := process.Output(ctx, "git", "-C", dir, "log", "-g", "-1", "--no-show-signature",
		"--date=unix", "--format=%gD", ref, "--")
	if err != nil {
		return false, err
	}
	return staleReflog(entry, cutoff)
}

func staleReflog(entry string, cutoff int64) (bool, error) {
	if entry == "" {
		return true, nil
	}
	_, date, found := strings.Cut(entry, "@{")
	unix, closed := strings.CutSuffix(date, "}")
	moved, err := strconv.ParseInt(unix, 10, 64)
	if !found || !closed || err != nil {
		return false, fmt.Errorf("invalid reflog date in %q", entry)
	}
	return moved <= cutoff, nil
}

func (target purgeTarget) remove(ctx context.Context) error {
	if target.Path != "" {
		ref := "HEAD"
		if target.Branch != "" {
			ref = "refs/heads/" + target.Branch
		}
		head, err := process.QuietOutput(ctx, "git", "-C", target.Path, "rev-parse", "HEAD", "--symbolic-full-name", "HEAD")
		if err != nil || head != target.Head+"\n"+ref {
			return fmt.Errorf("my branch purge: worktree changed, refusing to remove %q", target.Path)
		}
		if err := process.Run(ctx, "git", "worktree", "remove", "--force", "--", target.Path); err != nil {
			return err
		}
	}
	if target.Branch == "" {
		return nil
	}
	head, err := process.QuietOutput(ctx, "git", "rev-parse", "--verify", "refs/heads/"+target.Branch)
	if err != nil || head != target.Head {
		return fmt.Errorf("my branch purge: branch changed, refusing to delete %q", target.Branch)
	}
	return process.Run(ctx, "git", "branch", "-D", "--", target.Branch)
}
