package git

import (
	"context"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

const originBranches = "refs/remotes/origin/"

func QuietOriginDefaultBranchAt(ctx context.Context, dir string) (string, error) {
	ref, err := process.QuietOutput(ctx, "git", "-C", dir, "symbolic-ref", originBranches+"HEAD")
	if err != nil {
		return "", err
	}
	if name, ok := strings.CutPrefix(ref, originBranches); ok {
		return name, nil
	}
	return "", nil
}

func HasOriginBranch(ctx context.Context, name string) bool {
	return HasRef(ctx, originBranches+name)
}

func FetchAllPrune(ctx context.Context) error {
	return process.Run(ctx, "git", "fetch", "--all", "--prune")
}

func UpdateOriginHead(ctx context.Context) error {
	_, err := process.Output(ctx, "git", "remote", "set-head", "origin", "--auto")
	return err
}

func OriginPushURLs(ctx context.Context) ([]string, error) {
	urls, err := process.Output(ctx, "git", "remote", "get-url", "--push", "--all", "origin")
	if err != nil || urls == "" {
		return nil, err
	}
	return strings.Split(urls, "\n"), nil
}

type RemoteBranch struct {
	Name, Head string
}

func RemoteBranches(ctx context.Context, url string) ([]RemoteBranch, error) {
	refs, err := process.Output(ctx, "git", "ls-remote", "--heads", "--", url)
	if err != nil {
		return nil, err
	}
	return parseRemoteBranches(refs), nil
}

func parseRemoteBranches(refs string) []RemoteBranch {
	var branches []RemoteBranch
	for line := range strings.SplitSeq(refs, "\n") {
		if head, name, found := strings.Cut(line, "\trefs/heads/"); found {
			branches = append(branches, RemoteBranch{Name: name, Head: head})
		}
	}
	return branches
}

func DeleteOriginBranch(ctx context.Context, branch RemoteBranch) error {
	ref := "refs/heads/" + branch.Name
	return process.Run(ctx, "git", "push", "--force-with-lease="+ref+":"+branch.Head, "origin", ":"+ref)
}
