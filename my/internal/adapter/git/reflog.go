package git

import (
	"cmp"
	"context"
	"fmt"
	"slices"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/filesystem"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
	"github.com/her0e1c1/dotfiles/my/internal/core/lines"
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
		if tree.Unavailable || strings.Trim(tree.Head, "0") == "" || !filesystem.Directory(tree.Path) {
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

func LastBranchMove(ctx context.Context, name string) (int64, bool, error) {
	return lastMove(ctx, ".", "refs/heads/"+name)
}

func LastHeadMove(ctx context.Context, dir string) (int64, bool, error) {
	return lastMove(ctx, dir, "HEAD")
}

func lastMove(ctx context.Context, dir, ref string) (int64, bool, error) {
	entry, err := process.Output(ctx, "git", "-C", dir, "log", "-g", "-1", "--no-show-signature",
		"--date=unix", "--format=%gD", ref, "--")
	if err != nil {
		return 0, false, err
	}
	return parseMove(entry)
}

func parseMove(entry string) (int64, bool, error) {
	if entry == "" {
		return 0, false, nil
	}
	_, date, found := strings.Cut(entry, "@{")
	unix, closed := strings.CutSuffix(date, "}")
	moved, err := strconv.ParseInt(unix, 10, 64)
	if !found || !closed || err != nil {
		return 0, false, fmt.Errorf("invalid reflog date in %q", entry)
	}
	return moved, true, nil
}
