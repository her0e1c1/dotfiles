package main

import (
	"cmp"
	"context"
	"fmt"
	"os"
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

func repositoryRoots(ctx context.Context, directories []string, includeLinked bool) ([]string, error) {
	roots, err := readGitInOrder(ctx, directories, func(dir string) (string, error) {
		paths, err := quietOutput(ctx, "git", "-C", dir, "rev-parse",
			"--path-format=absolute", "--git-dir", "--git-common-dir", "--show-toplevel")
		gitDir, rest, _ := strings.Cut(paths, "\n")
		commonDir, root, _ := strings.Cut(rest, "\n")
		if err != nil || (!includeLinked && gitDir != commonDir) {
			root = ""
		}
		return root, nil
	})
	if err != nil {
		return nil, err
	}
	return unique(roots), nil
}

func repositoryHistory() *cobra.Command {
	list := &cobra.Command{
		Use:   "list [--] [term ...]",
		Short: "Print the repositories that contain every term, newest first",
		Args:  validTerms,
		RunE:  listRepositories,
	}
	command := &cobra.Command{
		Use:     "repository_history",
		Aliases: []string{"rh"},
		Short:   "Search visited Git repositories, excluding linked worktrees",
		Args:    cobra.NoArgs,
		RunE:    list.RunE,
	}
	command.AddCommand(
		list,
		&cobra.Command{
			Use:   "cd [--] [query]",
			Short: "Pick another repository in fzf and change to it",
			RunE:  pickRepository,
		},
		&cobra.Command{
			Use:   "copy [--] [query]",
			Short: "Pick a repository in fzf and copy its path",
			RunE:  pickRepository,
		},
	)
	return command
}

func visitedRepositories(ctx context.Context) ([]string, error) {
	settings, err := loadSettings()
	if err != nil {
		return nil, err
	}
	visits, err := readHistory(settings.DirectoryHistory, false, false)
	if err != nil {
		return nil, err
	}
	return repositoryRoots(ctx, existing(visits.keys(), true), false)
}

func listRepositories(cmd *cobra.Command, terms []string) error {
	roots, err := visitedRepositories(cmd.Context())
	if err != nil {
		return err
	}
	_, err = listHistory(roots, terms, "")
	return err
}

func pickRepository(cmd *cobra.Command, words []string) error {
	ctx := cmd.Context()
	roots, err := visitedRepositories(ctx)
	if err != nil {
		return err
	}
	cd := cmd.Name() == "cd"
	if cd {
		roots = withoutCurrent(roots)
	}
	selected, err := pick(ctx, roots, cmd.Name(), words)
	if err != nil {
		return err
	}
	if cd {
		return changeDirectory(selected[0], true)
	}
	return copyToClipboard(ctx, strings.NewReader(selected[0]))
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

func recentBranches(ctx context.Context, root string, all bool) (string, []string, error) {
	current, err := output(ctx, "git", "branch", "--show-current")
	if err != nil {
		return "", nil, err
	}
	refs, err := output(ctx, "git", "for-each-ref", "--format=%(refname:lstrip=2)", "refs/heads")
	if err != nil {
		return "", nil, err
	}
	local := make(map[string]bool)
	for name := range strings.SplitSeq(refs, "\n") {
		local[name] = true
	}

	visits, err := branchVisits(ctx, root, all)
	if err != nil {
		return "", nil, err
	}
	var names []string
	for _, visit := range visits {
		if local[visit.name] {
			names = append(names, visit.name)
		}
	}
	if current != "" && (!all || !slices.Contains(names, current)) {
		names = append([]string{current}, names...)
	}
	return current, unique(names), nil
}

func branchVisits(ctx context.Context, root string, all bool) ([]branchVisit, error) {
	trees, err := readWorktrees(ctx)
	if err != nil {
		return nil, err
	}
	histories, err := readGitInOrder(ctx, trees, func(tree worktree) ([]branchVisit, error) {
		path := tree.path
		if (!all && path != root) || tree.unavailable || strings.Trim(tree.head, "0") == "" {
			return nil, nil
		}
		if info, statErr := os.Stat(path); statErr == nil && info.IsDir() {
			return worktreeVisits(ctx, path, tree.branch)
		}
		return nil, nil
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
			selected, err := pick(ctx, branches, "copy", words)
			if err != nil {
				return err
			}
			return copyToClipboard(ctx, strings.NewReader(selected[0]))
		},
	}
	copyName.Flags().BoolVar(&copyAll, "all", false, allWorktrees)
	command := &cobra.Command{
		Use:     "branch_history",
		Aliases: []string{"bh"},
		Short:   "Search the recent branches of this Git repository",
		Args:    cobra.NoArgs,
		RunE:    list.RunE,
	}
	command.AddCommand(list, copyName, &cobra.Command{
		Use:   "switch [--] [query]",
		Short: "Pick a branch in fzf and switch to it or enter its worktree",
		RunE: func(cmd *cobra.Command, words []string) error {
			ctx := cmd.Context()
			current, branches, err := visitedBranches(ctx, true)
			if err != nil {
				return err
			}
			branches = slices.DeleteFunc(branches, func(name string) bool { return name == current })
			selected, err := pick(ctx, branches, "switch", words)
			if err != nil {
				return err
			}
			return switchBranch(ctx, selected[0])
		},
	})
	return command
}

func visitedBranches(ctx context.Context, all bool) (string, []string, error) {
	root, err := output(ctx, "git", "rev-parse", "--show-toplevel")
	if err != nil {
		return "", nil, err
	}
	return recentBranches(ctx, root, all)
}
