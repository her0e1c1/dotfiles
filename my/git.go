package main

import (
	"cmp"
	"os"
	"slices"
	"strconv"
	"strings"
)

func repositoryRoots(directories []string) []string {
	var roots []string
	// Each visit may belong to a nested repository or a linked worktree.
	for _, dir := range directories {
		root, err := quietOutput("git", "-C", dir, "rev-parse", "--show-toplevel")
		if err == nil {
			roots = append(roots, root)
		}
	}
	return unique(roots)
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

func branchHistory(action string, words []string) error {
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

func navigate(words []string) error {
	dirs, err := existingPaths(os.Getenv("MYDIRS_HISTORY"), true)
	if err != nil {
		return err
	}
	files, err := existingPaths(os.Getenv("RECENT_FILES"), false)
	if err != nil {
		return err
	}
	var rows []string
	roots := make(map[string]bool)
	for _, root := range repositoryRoots(dirs) {
		roots[root] = true
		rows = append(rows, "[repo] "+root)
	}
	for _, dir := range dirs {
		if !roots[dir] {
			rows = append(rows, "[dir] "+dir)
		}
	}
	for _, file := range files {
		rows = append(rows, "[file] "+file)
	}
	if root, err := quietOutput("git", "rev-parse", "--show-toplevel"); err == nil {
		current, branches, err := recentBranches(root, true)
		if err != nil {
			return err
		}
		for _, name := range branches {
			if name != current {
				rows = append(rows, "[branch] "+name)
			}
		}
	}
	selected, err := pick(rows, "go", words)
	if err != nil {
		return err
	}
	tag, value, _ := strings.Cut(selected[0], " ")
	switch tag {
	case "[file]":
		return shellAction("open_file", value)
	case "[branch]":
		return switchBranch(value)
	default:
		return shellAction("cdls", value)
	}
}
