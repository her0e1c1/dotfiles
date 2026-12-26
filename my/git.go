package main

import (
	"cmp"
	"os"
	"slices"
	"strconv"
	"strings"
	"sync"

	"github.com/spf13/cobra"
)

func repositoryRoots(directories []string) []string {
	// Keep the order of the visits, whichever Git process ends first.
	roots := make([]string, len(directories))
	var group sync.WaitGroup
	slots := make(chan struct{}, 8)
	// Each visit may belong to a nested repository or a linked worktree.
	for i, dir := range directories {
		slots <- struct{}{}
		group.Go(func() {
			defer func() { <-slots }()
			if root, err := quietOutput("git", "-C", dir, "rev-parse", "--show-toplevel"); err == nil {
				roots[i] = root
			}
		})
	}
	group.Wait()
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
			Short: "Pick a repository in fzf and change to it",
			RunE: func(_ *cobra.Command, words []string) error {
				return pickRepository("cd", "cdls", words)
			},
		},
		&cobra.Command{
			Use:   "copy [--] [query]",
			Short: "Pick a repository in fzf and copy its path",
			RunE: func(_ *cobra.Command, words []string) error {
				return pickRepository("copy", "copy", words)
			},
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
	// The history keeps missing directories. Do not start Git for each of them.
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

func pickRepository(prompt, action string, words []string) error {
	roots, err := visitedRepositories()
	if err != nil {
		return err
	}
	if action == "cdls" {
		roots = withoutCurrent(roots)
	}
	selected, err := pick(roots, prompt, words)
	if err != nil {
		return err
	}
	return shellAction(action, selected[0])
}

type branchVisit struct {
	time int64
	name string
}

func worktreeVisits(path, checkedOut string) ([]branchVisit, error) {
	// %gD dates the checkout itself, even when switching to an old commit.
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
	// A new worktree may have no switches. A rename can leave only the old
	// branch name in the reflog, so also include the checked-out name last.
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

	// Porcelain -z leaves paths intact and includes detached worktrees.
	trees, err := output("git", "worktree", "list", "--porcelain", "-z")
	if err != nil {
		return "", nil, err
	}
	var visits []branchVisit
	for record := range strings.SplitSeq(trees, "\x00\x00") {
		fields := make(map[string]string)
		for field := range strings.SplitSeq(record, "\x00") {
			key, value, _ := strings.Cut(field, " ")
			fields[key] = value
		}
		path := fields["worktree"]
		_, bare := fields["bare"]
		_, prunable := fields["prunable"]
		if (!all && path != root) || bare || prunable || strings.Trim(fields["HEAD"], "0") == "" {
			continue
		}
		if info, err := os.Stat(path); err != nil || !info.IsDir() {
			continue
		}
		history, err := worktreeVisits(path, strings.TrimPrefix(fields["branch"], "refs/heads/"))
		if err != nil {
			return "", nil, err
		}
		visits = append(visits, history...)
	}

	// Preserve reflog order for multiple switches during the same second.
	slices.SortStableFunc(visits, func(a, b branchVisit) int { return cmp.Compare(b.time, a.time) })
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

func switchBranch(name string) error {
	// Recheck after fzf closes. Another pane may have switched branches.
	path, err := output("git", "for-each-ref", "--format=%(worktreepath)", "refs/heads/"+name)
	if err != nil {
		return err
	}
	if path != "" {
		return shellAction("cdls", path)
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
			return shellAction("copy", selected[0])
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
