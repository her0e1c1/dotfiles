package main

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"time"

	"github.com/spf13/cobra"
)

const pullRequestLimit = 1000

func branchCleanCommand() *cobra.Command {
	var weeksText string
	var weeks int64
	var yes bool
	cmd := &cobra.Command{
		Use:   "clean",
		Short: "Preview stale local branches and worktrees, or force-delete them with -y",
		Long: `Fetch and prune remote-tracking refs and prune stale worktree records.
Stop if origin/HEAD cannot be verified against origin's default branch.

List local branches and detached worktrees whose last commit and latest
entries in the branch and worktree HEAD reflogs are all at least N weeks
old. With no reflog, only the commit date counts.

Keep the current and main checkouts, locked worktrees,
worktrees that contain another worktree, origin's default branch and the
heads of open GitHub pull requests.

With -y, delete matching branches even if unmerged and remove matching
worktrees including uncommitted changes and untracked files.`,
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
			return cleanBranches(cmd.Context(), time.Now().Unix()-weeks*7*24*60*60, yes)
		},
	}
	cmd.Flags().StringVarP(&weeksText, "weeks", "w", "1", "Require at least `N` weeks of inactivity")
	cmd.Flags().BoolVarP(&yes, "yes", "y", false, "Force-delete all matches, including worktrees with local changes")
	return cmd
}

func cleanBranches(ctx context.Context, cutoff int64, yes bool) error {
	current, err := output(ctx, "git", "rev-parse", "--show-toplevel")
	if err != nil {
		return err
	}
	if !hasCommand("gh") {
		return errors.New("my branch clean: gh is required to check open pull requests")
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
		return previewTargets(targets)
	}
	return removeTargets(ctx, targets)
}

type cleanTarget struct {
	worktree

	date string
}

func previewTargets(targets []cleanTarget) error {
	for _, target := range targets {
		if _, err := fmt.Println(target.row()); err != nil {
			return err
		}
	}
	_, err := fmt.Printf("%d local branch(es) or worktree(s) matched.\n", len(targets))
	return err
}

func (target cleanTarget) row() string {
	name := target.branch
	if name == "" {
		name = "(detached)"
	}
	row := name + "\t" + target.date
	if target.path != "" {
		row += "\tworktree: " + target.path
	}
	return row
}

func removeTargets(ctx context.Context, targets []cleanTarget) error {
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
			report(err)
			failed = errFailed
		}
	}
	return failed
}

func pruneStaleRecords(ctx context.Context) error {
	if err := run(ctx, "git", "fetch", "--all", "--prune"); err != nil {
		return err
	}
	return run(ctx, "git", "worktree", "prune")
}

func protectedBranches(ctx context.Context) (map[string]bool, error) {
	base, err := defaultBranch(ctx)
	if err != nil {
		return nil, err
	}
	refs, err := output(ctx, "git", "ls-remote", "--symref", "origin", "HEAD")
	if err != nil {
		return nil, fmt.Errorf("my branch clean: failed to verify origin's default branch: %w", err)
	}
	head, _, _ := strings.Cut(refs, "\n")
	if head != "ref: refs/heads/"+base+"\tHEAD" {
		return nil, errors.New("my branch clean: cannot confirm origin/HEAD. " +
			"Run 'git remote set-head origin --auto' to refresh it")
	}
	heads, err := output(ctx, "env", "-u", "GH_REPO", "gh", "pr", "list", "--state", "open",
		"--limit", strconv.Itoa(pullRequestLimit), "--json", "headRefName", "--jq", ".[].headRefName")
	if err != nil {
		return nil, fmt.Errorf("my branch clean: failed to retrieve open pull requests: %w", err)
	}
	branches := strings.Split(heads, "\n")
	if len(branches) >= pullRequestLimit {
		return nil, fmt.Errorf("my branch clean: reached the %d pull request limit, cannot verify all open branches",
			pullRequestLimit)
	}
	keep := map[string]bool{base: true}
	for _, branch := range branches {
		keep[branch] = true
	}
	return keep, nil
}

func staleBranches(ctx context.Context, current string, keep map[string]bool, cutoff int64) ([]cleanTarget, error) {
	trees, err := readWorktrees(ctx)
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

func splitWorktrees(trees []worktree, current string, keep map[string]bool) (map[string]string, []worktree) {
	checkedOut := make(map[string]string)
	var detached []worktree
	for i, tree := range trees {
		if i == 0 || sameDirectory(tree.path, current) || tree.locked || tree.unavailable ||
			containsWorktree(tree.path, trees) {
			keep[tree.branch] = true
		} else if tree.branch == "" {
			detached = append(detached, tree)
		} else if _, exists := checkedOut[tree.branch]; exists {
			keep[tree.branch] = true
		} else {
			checkedOut[tree.branch] = tree.path
		}
	}
	return checkedOut, detached
}

func staleLocalBranches(
	ctx context.Context, checkedOut map[string]string, keep map[string]bool, cutoff int64,
) ([]cleanTarget, error) {
	const format = "%(refname:lstrip=2)%09%(objectname)%09%(committerdate:unix)%09%(committerdate:short)"
	const fieldCount = 4
	refs, err := output(ctx, "git", "for-each-ref", "--sort=committerdate", "--format="+format, "refs/heads")
	if err != nil {
		return nil, err
	}
	var targets []cleanTarget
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
		tree := worktree{
			path: checkedOut[name], branch: name, head: fields[1],
			locked: false, unavailable: false,
		}
		old, err := tree.stale(ctx, fields[2], cutoff)
		if err != nil {
			return nil, err
		}
		if old {
			targets = append(targets, cleanTarget{tree, fields[3]})
		}
	}
	return targets, nil
}

func staleDetached(ctx context.Context, detached []worktree, cutoff int64) ([]cleanTarget, error) {
	var targets []cleanTarget
	for _, tree := range detached {
		dates, err := output(ctx, "git", "show", "-s", "--no-show-signature", "--format=%ct%x09%cs", tree.head, "--")
		if err != nil {
			return nil, err
		}
		committed, date, _ := strings.Cut(dates, "\t")
		old, err := tree.stale(ctx, committed, cutoff)
		if err != nil {
			return nil, err
		}
		if old {
			targets = append(targets, cleanTarget{tree, date})
		}
	}
	return targets, nil
}

func containsWorktree(dir string, trees []worktree) bool {
	for _, tree := range trees {
		path, err := filepath.EvalSymlinks(tree.path)
		if err != nil {
			path = tree.path
		}
		for parent := filepath.Dir(path); parent != filepath.Dir(parent); parent = filepath.Dir(parent) {
			if sameDirectory(parent, dir) {
				return true
			}
		}
	}
	return false
}

func sameDirectory(a, b string) bool {
	left, err := os.Stat(a)
	if err != nil {
		return false
	}
	right, err := os.Stat(b)
	return err == nil && os.SameFile(left, right)
}

func (tree worktree) stale(ctx context.Context, committed string, cutoff int64) (bool, error) {
	timestamp, err := strconv.ParseInt(committed, 10, 64)
	if err != nil || timestamp > cutoff {
		return false, err
	}
	if tree.branch != "" {
		old, err := staleRef(ctx, ".", "refs/heads/"+tree.branch, cutoff)
		if err != nil || !old {
			return false, err
		}
	}
	if tree.path == "" {
		return true, nil
	}
	return staleRef(ctx, tree.path, "HEAD", cutoff)
}

func staleRef(ctx context.Context, dir, ref string, cutoff int64) (bool, error) {
	entry, err := output(ctx, "git", "-C", dir, "log", "-g", "-1", "--no-show-signature",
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

func (target cleanTarget) remove(ctx context.Context) error {
	if target.path != "" {
		ref := "HEAD"
		if target.branch != "" {
			ref = "refs/heads/" + target.branch
		}
		head, err := quietOutput(ctx, "git", "-C", target.path, "rev-parse", "HEAD", "--symbolic-full-name", "HEAD")
		if err != nil || head != target.head+"\n"+ref {
			return fmt.Errorf("my branch clean: worktree changed, refusing to remove %q", target.path)
		}
		if err := run(ctx, "git", "worktree", "remove", "--force", "--", target.path); err != nil {
			return err
		}
	}
	if target.branch == "" {
		return nil
	}
	head, err := quietOutput(ctx, "git", "rev-parse", "--verify", "refs/heads/"+target.branch)
	if err != nil || head != target.head {
		return fmt.Errorf("my branch clean: branch changed, refusing to delete %q", target.branch)
	}
	return run(ctx, "git", "branch", "-D", "--", target.branch)
}
