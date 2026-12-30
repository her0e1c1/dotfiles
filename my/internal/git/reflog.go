package git

import (
	"cmp"
	"context"
	"slices"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/lines"
	"github.com/her0e1c1/dotfiles/my/internal/process"
)

type branchVisit struct {
	time int64
	name string
}

func worktreeVisits(ctx context.Context, path, checkedOut string) ([]branchVisit, error) {
	log, err := process.Output(ctx, "git", "-C", path, "reflog", "show", "--date=unix", "--format=%gD%x09%gs", "HEAD")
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

func RecentBranches(ctx context.Context, trees []Worktree) ([]string, error) {
	refs, err := process.Output(ctx, "git", "for-each-ref", "--format=%(refname:lstrip=2)", "refs/heads")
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
	return lines.Unique(names), nil
}

func branchVisits(ctx context.Context, trees []Worktree) ([]branchVisit, error) {
	histories, err := ReadInOrder(ctx, trees, func(tree Worktree) ([]branchVisit, error) {
		if tree.Unavailable || strings.Trim(tree.Head, "0") == "" || !fsutil.Directory(tree.Path) {
			return nil, nil
		}
		return worktreeVisits(ctx, tree.Path, tree.Branch)
	})
	if err != nil {
		return nil, err
	}

	visits := slices.Concat(histories...)
	slices.SortStableFunc(visits, func(a, b branchVisit) int { return cmp.Compare(b.time, a.time) })
	return visits, nil
}
