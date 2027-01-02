package git

import (
	"context"
	"fmt"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

func CurrentBranch(ctx context.Context) (string, error) {
	return process.Output(ctx, "git", "branch", "--show-current")
}

func QuietCurrentBranchAt(ctx context.Context, dir string) (string, error) {
	return process.QuietOutput(ctx, "git", "-C", dir, "branch", "--show-current")
}

func QuietShortHeadAt(ctx context.Context, dir string) (string, error) {
	return process.QuietOutput(ctx, "git", "-C", dir, "rev-parse", "--short", "HEAD")
}

type Branch struct {
	Name, Remote string
}

func (b Branch) Ref() string {
	if b.Remote == "" {
		return b.LocalRef()
	}
	return "refs/remotes/" + b.Remote + "/" + b.Name
}

func (b Branch) LocalRef() string {
	return "refs/heads/" + b.Name
}

func Branches(ctx context.Context) ([]Branch, error) {
	const format = "%(refname)%09%(symref)"
	refs, err := process.Output(ctx, "git", "for-each-ref", "--sort=-committerdate", "--format="+format,
		"refs/heads", "refs/remotes")
	if err != nil {
		return nil, err
	}
	return parseBranches(refs), nil
}

func parseBranches(refs string) []Branch {
	var branches []Branch
	for line := range strings.SplitSeq(refs, "\n") {
		ref, target, _ := strings.Cut(line, "\t")
		if target != "" {
			continue
		}
		if name, ok := strings.CutPrefix(ref, "refs/heads/"); ok {
			branches = append(branches, Branch{Name: name, Remote: ""})
		}
		if tracked, ok := strings.CutPrefix(ref, "refs/remotes/"); ok {
			remote, name, _ := strings.Cut(tracked, "/")
			if name != "" && tracked != remote+"/HEAD" {
				branches = append(branches, Branch{Name: name, Remote: remote})
			}
		}
	}
	return branches
}

func OtherLocalBranches(ctx context.Context) ([]string, error) {
	const format = "%(HEAD)%(refname:lstrip=2)"
	refs, err := process.Output(ctx, "git", "for-each-ref", "--sort=-committerdate", "--format="+format, "refs/heads")
	if err != nil {
		return nil, err
	}
	var names []string
	for line := range strings.SplitSeq(refs, "\n") {
		if name, ok := strings.CutPrefix(line, " "); ok {
			names = append(names, name)
		}
	}
	return names, nil
}

type CommitTime struct {
	Unix  int64
	Short string
}

type BranchTip struct {
	Name, Head string
	Committed  CommitTime
}

func BranchTipsOldestFirst(ctx context.Context) ([]BranchTip, error) {
	const format = "%(refname:lstrip=2)%09%(objectname)%09%(committerdate:unix)%09%(committerdate:short)"
	const fieldCount = 4
	refs, err := process.Output(ctx, "git", "for-each-ref", "--sort=committerdate", "--format="+format, "refs/heads")
	if err != nil {
		return nil, err
	}
	var tips []BranchTip
	for row := range strings.SplitSeq(refs, "\n") {
		if row == "" {
			continue
		}
		fields := strings.Split(row, "\t")
		if len(fields) != fieldCount {
			return nil, fmt.Errorf("invalid local branch record %q", row)
		}
		unix, err := strconv.ParseInt(fields[2], 10, 64)
		if err != nil {
			return nil, err
		}
		tips = append(tips, BranchTip{Name: fields[0], Head: fields[1], Committed: CommitTime{unix, fields[3]}})
	}
	return tips, nil
}

func CommitTimeOf(ctx context.Context, rev string) (CommitTime, error) {
	dates, err := process.Output(ctx, "git", "show", "-s", "--no-show-signature", "--format=%ct%x09%cs", rev, "--")
	if err != nil {
		return CommitTime{}, err
	}
	committed, short, _ := strings.Cut(dates, "\t")
	unix, err := strconv.ParseInt(committed, 10, 64)
	return CommitTime{unix, short}, err
}

func QuietCheckedOutAt(ctx context.Context, dir string) (Worktree, error) {
	out, err := process.QuietOutput(ctx, "git", "-C", dir, "rev-parse", "HEAD", "--symbolic-full-name", "HEAD")
	if err != nil {
		return Worktree{}, err
	}
	head, ref, _ := strings.Cut(out, "\n")
	tree := Worktree{Path: dir, Branch: "", Head: head, Locked: false, Unavailable: false}
	if ref == "HEAD" {
		return tree, nil
	}
	branch, ok := strings.CutPrefix(ref, "refs/heads/")
	if !ok || branch == "" {
		return Worktree{}, fmt.Errorf("HEAD in %q is not a local branch: %q", dir, ref)
	}
	tree.Branch = branch
	return tree, nil
}

func QuietBranchHead(ctx context.Context, name string) (string, error) {
	return process.QuietOutput(ctx, "git", "rev-parse", "--verify", "refs/heads/"+name)
}

func ForceDeleteBranch(ctx context.Context, name string) error {
	return process.Run(ctx, "git", "branch", "-D", "--", name)
}
