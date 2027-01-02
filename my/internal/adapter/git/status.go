package git

import (
	"context"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

func QuietChangeCountAt(ctx context.Context, dir string) (int, error) {
	changes, err := process.QuietOutput(ctx, "git", "--no-optional-locks", "-C", dir, "status", "--porcelain",
		"--untracked-files=normal", "--ignore-submodules=none")
	if err != nil || changes == "" {
		return 0, err
	}
	return strings.Count(changes, "\n") + 1, nil
}

type Change struct {
	Path      string
	Untracked bool
}

func QuietChangesAt(ctx context.Context, dir string) ([]Change, error) {
	status, err := process.QuietOutput(ctx, "git", "--no-optional-locks", "-C", dir, "status",
		"--porcelain=v1", "-z", "--no-renames", "--untracked-files=all")
	if err != nil {
		return nil, err
	}
	return parseChanges(status), nil
}

func parseChanges(data string) []Change {
	var changes []Change
	for record := range strings.SplitSeq(data, "\x00") {
		const prefix = 3
		if len(record) > prefix {
			changes = append(changes, Change{Path: record[prefix:], Untracked: strings.HasPrefix(record, "?? ")})
		}
	}
	return changes
}

type DiffStat struct {
	Added, Deleted int
}

func QuietDiffStatAt(ctx context.Context, dir, rev string) (DiffStat, error) {
	data, err := process.QuietOutput(ctx, "git", "-C", dir, "diff", "--no-ext-diff", "--no-textconv",
		"--no-renames", "--numstat", "-z", rev, "--")
	if err != nil {
		return DiffStat{}, err
	}
	return parseDiffStat(data), nil
}

func parseDiffStat(data string) DiffStat {
	var stat DiffStat
	for record := range strings.SplitSeq(data, "\x00") {
		plus, rest, _ := strings.Cut(record, "\t")
		minus, _, _ := strings.Cut(rest, "\t")
		added, e1 := strconv.Atoi(plus)
		deleted, e2 := strconv.Atoi(minus)
		if e1 != nil || e2 != nil {
			continue
		}
		stat.Added += added
		stat.Deleted += deleted
	}
	return stat
}

func BranchStatus(ctx context.Context) (string, error) {
	return process.QuietOutput(ctx, "git", "--no-optional-locks", "status", "--branch", "--porcelain=v1",
		"--untracked-files=normal", "--ignore-submodules=none")
}

func LastCommit(ctx context.Context) (string, error) {
	return process.QuietOutput(ctx, "git", "log", "-1", "--no-show-signature", "--format=%h %s")
}

func Config(ctx context.Context, key string) (string, error) {
	return process.QuietOutput(ctx, "git", "config", "--get", key)
}

func ShowStatus(ctx context.Context) error { return process.Run(ctx, "git", "status", "-sb") }

func ShowDiff(ctx context.Context, path string) error {
	return process.Run(ctx, "git", "-C", path, "diff", "HEAD", "--")
}

func ShowBranchStatus(ctx context.Context) error {
	return process.Run(ctx, "git", "status", "--short", "--branch")
}
