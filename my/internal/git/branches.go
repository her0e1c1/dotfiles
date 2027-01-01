package git

import (
	"context"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/process"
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
