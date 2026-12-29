package main

import (
	"cmp"
	"context"
	"fmt"
	"slices"
	"strconv"
	"strings"

	"github.com/spf13/cobra"
	"golang.org/x/sync/errgroup"
)

func readGitInOrder[T, R any](ctx context.Context, items []T, read func(T) (R, error)) ([]R, error) {
	const maxConcurrentGitReads = 8
	results := make([]R, len(items))
	var group errgroup.Group
	group.SetLimit(maxConcurrentGitReads)
	for i, item := range items {
		if ctx.Err() != nil {
			break
		}
		group.Go(func() error {
			result, err := read(item)
			results[i] = result
			return err
		})
	}
	if err := group.Wait(); err != nil {
		return nil, err
	}
	return results, ctx.Err()
}

type gitCheckout struct {
	root, commonDir string
	linked          bool
}

func gitPaths(ctx context.Context, dir string, flags ...string) (string, error) {
	args := []string{"-C", dir, "rev-parse", "--path-format=absolute"}
	out, err := quietCommand(ctx, "git", append(args, flags...)...).Output()
	return strings.TrimSuffix(string(out), "\n"), err
}

func checkoutAt(ctx context.Context, dir string) gitCheckout {
	flags := []string{"--git-dir", "--git-common-dir", "--show-toplevel"}
	out, err := gitPaths(ctx, dir, flags...)
	if err != nil {
		return gitCheckout{}
	}
	paths := strings.Split(out, "\n")
	if len(paths) != len(flags) {
		paths = make([]string, len(flags))
		for i, flag := range flags {
			paths[i], err = gitPaths(ctx, dir, flag)
			if err != nil {
				return gitCheckout{}
			}
		}
	}
	return gitCheckout{root: paths[2], commonDir: paths[1], linked: paths[0] != paths[1]}
}

func readCheckouts(ctx context.Context, paths []string) ([]gitCheckout, error) {
	return readGitInOrder(ctx, paths, func(path string) (gitCheckout, error) {
		return checkoutAt(ctx, path), nil
	})
}

func mainRepositoryRoots(ctx context.Context, directories []string) ([]string, error) {
	checkouts, err := readCheckouts(ctx, directories)
	if err != nil {
		return nil, err
	}
	var roots []string
	for _, tree := range checkouts {
		if !tree.linked {
			roots = append(roots, tree.root)
		}
	}
	return unique(roots), nil
}

func repositoryHistory() *cobra.Command {
	return withDefault(&cobra.Command{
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
			selected, err := pick(ctx, withoutCurrent(roots), "cd", words)
			if err != nil {
				return err
			}
			return changeDirectory(selected[0], true)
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
			return copyPicked(ctx, roots, words)
		},
	})
}

func visitedRepositories(ctx context.Context) ([]string, error) {
	visits, err := readHistory(directoryHistoryPath(), false, false)
	if err != nil {
		return nil, err
	}
	return mainRepositoryRoots(ctx, existing(visits.keys(), true))
}

func listRepositories(cmd *cobra.Command, terms []string) error {
	roots, err := visitedRepositories(cmd.Context())
	if err != nil {
		return err
	}
	_, err = listHistory(roots, terms, "")
	return err
}

type branchVisit struct {
	time int64
	name string
}

func worktreeVisits(ctx context.Context, path, checkedOut string) ([]branchVisit, error) {
	log, err := output(ctx, "git", "-C", path, "reflog", "show", "--date=unix", "--format=%gD%x09%gs", "HEAD")
	if err != nil {
		return nil, err
	}
	return parseVisits(log, checkedOut), nil
}

func parseVisits(log, checkedOut string) []branchVisit {
	var visits []branchVisit
	var oldest int64
	initial := checkedOut
	for line := range strings.SplitSeq(log, "\n") {
		date, message, ok := strings.Cut(line, "}\t")
		if !ok {
			continue
		}
		timestamp, err := strconv.ParseInt(strings.TrimPrefix(date, "HEAD@{"), 10, 64)
		if err != nil {
			continue
		}
		oldest = timestamp
		move, ok := strings.CutPrefix(message, "checkout: moving from ")
		if !ok {
			continue
		}
		if from, to, ok := strings.Cut(move, " to "); ok {
			initial = from
			visits = append(visits, branchVisit{timestamp, to})
		}
	}
	return append(visits, branchVisit{oldest, initial}, branchVisit{0, checkedOut})
}

func recentBranches(ctx context.Context, trees []worktree) ([]string, error) {
	refs, err := output(ctx, "git", "for-each-ref", "--format=%(refname:lstrip=2)", "refs/heads")
	if err != nil {
		return nil, err
	}
	local := make(map[string]bool)
	for name := range strings.SplitSeq(refs, "\n") {
		local[name] = true
	}

	visits, err := branchVisits(ctx, trees)
	if err != nil {
		return nil, err
	}
	var names []string
	for _, visit := range visits {
		if local[visit.name] {
			names = append(names, visit.name)
		}
	}
	return unique(names), nil
}

func branchVisits(ctx context.Context, trees []worktree) ([]branchVisit, error) {
	histories, err := readGitInOrder(ctx, trees, func(tree worktree) ([]branchVisit, error) {
		if tree.unavailable || strings.Trim(tree.head, "0") == "" || !directory(tree.path) {
			return nil, nil
		}
		return worktreeVisits(ctx, tree.path, tree.branch)
	})
	if err != nil {
		return nil, err
	}

	visits := slices.Concat(histories...)
	slices.SortStableFunc(visits, func(a, b branchVisit) int { return cmp.Compare(b.time, a.time) })
	return visits, nil
}

func switchBranch(ctx context.Context, name string) error {
	row, err := output(ctx, "git", "for-each-ref",
		"--format=%(HEAD)%(refname:lstrip=2)%09%(worktreepath)", "refs/heads/"+name)
	if err != nil {
		return err
	}
	branch, path, _ := strings.Cut(row, "\t")
	if branch == "*"+name {
		return nil
	}
	if branch != " "+name {
		return fmt.Errorf("no local branch named %q", name)
	}
	if path != "" {
		return changeDirectory(path, true)
	}
	return run(ctx, "git", "switch", "--no-guess", "--", name)
}

func branchHistory() *cobra.Command {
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
			return copyPicked(ctx, branches, words)
		},
	}
	copyName.Flags().BoolVar(&copyAll, "all", false, allWorktrees)
	return withDefault(&cobra.Command{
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
			selected, err := pick(ctx, branches, "cd", words)
			if err != nil {
				return err
			}
			return switchBranch(ctx, selected[0])
		},
	}, list, copyName)
}

func visitedBranches(ctx context.Context, all bool) (string, []string, error) {
	root, err := output(ctx, "git", "rev-parse", "--show-toplevel")
	if err != nil {
		return "", nil, err
	}
	current, err := output(ctx, "git", "branch", "--show-current")
	if err != nil {
		return "", nil, err
	}
	trees, err := readWorktrees(ctx)
	if err != nil {
		return "", nil, err
	}
	if !all {
		trees = slices.DeleteFunc(trees, func(tree worktree) bool { return tree.path != root })
	}
	names, err := recentBranches(ctx, trees)
	if err != nil {
		return "", nil, err
	}
	if current != "" && (!all || !slices.Contains(names, current)) {
		names = slices.DeleteFunc(names, func(name string) bool { return name == current })
		names = append([]string{current}, names...)
	}
	return current, names, nil
}
