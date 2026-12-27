package main

import (
	"cmp"
	"fmt"
	"os"
	"slices"
	"strconv"
	"strings"

	"github.com/spf13/cobra"
	"golang.org/x/sync/errgroup"
)

func readGitInOrder[T, R any](items []T, read func(T) (R, error)) ([]R, error) {
	results := make([]R, len(items))
	var group errgroup.Group
	group.SetLimit(8)
	for i, item := range items {
		group.Go(func() error {
			result, err := read(item)
			results[i] = result
			return err
		})
	}
	if err := group.Wait(); err != nil {
		return nil, err
	}
	return results, nil
}

func repositoryRoots(directories []string) []string {
	roots, err := readGitInOrder(directories, func(dir string) (string, error) {
		root, err := quietOutput("git", "-C", dir, "rev-parse", "--show-toplevel")
		if err != nil {
			root = ""
		}
		return root, nil
	})
	if err != nil {
		return nil
	}
	return unique(roots)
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
		Short:   "Search the Git repositories of the visited directories (rh)",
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

func visitedRepositories() ([]string, error) {
	settings, err := loadSettings()
	if err != nil {
		return nil, err
	}
	visits, err := readHistory(settings.DirectoryHistory, false, false)
	if err != nil {
		return nil, err
	}
	return repositoryRoots(existing(visits.keys(), true)), nil
}

func listRepositories(_ *cobra.Command, terms []string) error {
	roots, err := visitedRepositories()
	if err != nil {
		return err
	}
	_, err = listHistory(roots, terms, "")
	return err
}

func pickRepository(cmd *cobra.Command, words []string) error {
	roots, err := visitedRepositories()
	if err != nil {
		return err
	}
	cd := cmd.Name() == "cd"
	if cd {
		roots = withoutCurrent(roots)
	}
	selected, err := pick(roots, cmd.Name(), words)
	if err != nil {
		return err
	}
	if cd {
		return changeDirectory(selected[0], true)
	}
	return copyToClipboard(strings.NewReader(selected[0]))
}

type branchVisit struct {
	time int64
	name string
}

func worktreeVisits(path, checkedOut string) ([]branchVisit, error) {
	log, err := output("git", "-C", path, "reflog", "show", "--date=unix", "--format=%gD%x09%gs", "HEAD")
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

func recentBranches(root string, all bool) (string, []string, error) {
	current, err := output("git", "branch", "--show-current")
	if err != nil {
		return "", nil, err
	}
	refs, err := output("git", "for-each-ref", "--format=%(refname:lstrip=2)", "refs/heads")
	if err != nil {
		return "", nil, err
	}
	local := make(map[string]bool)
	for name := range strings.SplitSeq(refs, "\n") {
		local[name] = true
	}

	visits, err := branchVisits(root, all)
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

func branchVisits(root string, all bool) ([]branchVisit, error) {
	trees, err := readWorktrees()
	if err != nil {
		return nil, err
	}
	histories, err := readGitInOrder(trees, func(tree worktree) ([]branchVisit, error) {
		path := tree.path
		if (!all && path != root) || tree.unavailable || strings.Trim(tree.head, "0") == "" {
			return nil, nil
		}
		if info, statErr := os.Stat(path); statErr == nil && info.IsDir() {
			return worktreeVisits(path, tree.branch)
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

func switchBranch(name string) error {
	row, err := output("git", "for-each-ref", "--format=%(HEAD)%(refname:lstrip=2)%09%(worktreepath)", "refs/heads/"+name)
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
	return run("git", "switch", "--no-guess", "--", name)
}

func branchHistory() *cobra.Command {
	const allWorktrees = "Include the branches of every worktree"
	var listAll, copyAll bool
	list := &cobra.Command{
		Use:   "list [flags] [--] [term ...]",
		Short: "Print the branches that contain every term, newest first",
		Args:  validTerms,
		RunE: func(_ *cobra.Command, terms []string) error {
			current, branches, err := visitedBranches(listAll)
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
		RunE: func(_ *cobra.Command, words []string) error {
			_, branches, err := visitedBranches(copyAll)
			if err != nil {
				return err
			}
			selected, err := pick(branches, "copy", words)
			if err != nil {
				return err
			}
			return copyToClipboard(strings.NewReader(selected[0]))
		},
	}
	copyName.Flags().BoolVar(&copyAll, "all", false, allWorktrees)
	command := &cobra.Command{
		Use:     "branch_history",
		Aliases: []string{"bh"},
		Short:   "Search the recent branches of this Git repository (bh)",
		Args:    cobra.NoArgs,
		RunE:    list.RunE,
	}
	command.AddCommand(list, copyName, &cobra.Command{
		Use:   "switch [--] [query]",
		Short: "Pick a branch in fzf and switch to it or enter its worktree",
		RunE: func(_ *cobra.Command, words []string) error {
			current, branches, err := visitedBranches(true)
			if err != nil {
				return err
			}
			branches = slices.DeleteFunc(branches, func(name string) bool { return name == current })
			selected, err := pick(branches, "switch", words)
			if err != nil {
				return err
			}
			return switchBranch(selected[0])
		},
	})
	return command
}

func visitedBranches(all bool) (string, []string, error) {
	root, err := output("git", "rev-parse", "--show-toplevel")
	if err != nil {
		return "", nil, err
	}
	return recentBranches(root, all)
}
