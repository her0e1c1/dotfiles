package main

import (
	"cmp"
	"os"
	"slices"
	"strconv"
	"strings"
	"sync"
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

func repositoryHistory(_ string, args []string) error {
	if len(args) == 0 {
		args = []string{"list"}
	}
	action, words := args[0], args[1:]
	if action == "list" {
		terms, _, err := listTerms("rh", words)
		if err != nil {
			return err
		}
		words = terms
	}
	settings, err := loadSettings()
	if err != nil {
		return err
	}
	visits, err := readHistory(settings.DirectoryHistory, false, false)
	if err != nil {
		return err
	}
	roots := repositoryRoots(visits.keys())
	if action == "list" {
		_, err := listHistory(roots, words, "")
		return err
	}
	selected, err := pick(roots, action, words)
	if err != nil {
		return err
	}
	if action == "cd" {
		return shellAction("cdls", selected[0])
	}
	return shellAction("copy", selected[0])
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

func branchHistory(_ string, args []string) error {
	if len(args) == 0 {
		args = []string{"list"}
	}
	action, words := args[0], args[1:]
	all := action == "switch"
	if len(words) > 0 && words[0] == "--all" {
		all = true
		words = words[1:]
	}
	if action == "list" {
		terms, _, err := listTerms("bh", words)
		if err != nil {
			return err
		}
		words = terms
	}
	root, err := output("git", "rev-parse", "--show-toplevel")
	if err != nil {
		return err
	}
	current, branches, err := recentBranches(root, all)
	if err != nil {
		return err
	}
	if action == "list" {
		_, err := listHistory(branches, words, current)
		return err
	}
	if action == "switch" {
		branches = slices.DeleteFunc(branches, func(name string) bool { return name == current })
	}
	selected, err := pick(branches, action, words)
	if err != nil {
		return err
	}
	if action == "switch" {
		return switchBranch(selected[0])
	}
	return shellAction("copy", selected[0])
}
