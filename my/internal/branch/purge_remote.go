package branch

import (
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/github"
	"github.com/her0e1c1/dotfiles/my/internal/process"
)

type githubRepository struct {
	NameWithOwner string `json:"nameWithOwner"`
	URL           string `json:"url"`
	DefaultBranch struct {
		Name string `json:"name"`
	} `json:"defaultBranchRef"`
}

type remoteHead struct {
	name, oid string
}

func originPushURL(ctx context.Context) (string, error) {
	url, err := process.Output(ctx, "git", "remote", "get-url", "--push", "--all", "origin")
	if err != nil {
		return "", err
	}
	if url == "" || strings.Contains(url, "\n") {
		return "", errors.New("my branch purge --remote: expected a single push URL for origin")
	}
	return url, nil
}

func purgeRemoteBranches(ctx context.Context, yes bool) error {
	url, err := originPushURL(ctx)
	if err != nil {
		return err
	}
	repo, err := originRepository(ctx, url)
	if err != nil {
		return err
	}
	closed, err := github.Remote(repo.URL).PullRequests(ctx, "closed", "headRefName,headRefOid,headRepository",
		"--author", "@me")
	if err != nil {
		return err
	}
	keep, err := protectedRemoteBranches(ctx, repo)
	if err != nil {
		return err
	}
	refs, err := process.Output(ctx, "git", "ls-remote", "--heads", "--", url)
	if err != nil {
		return err
	}
	targets := matchingHeads(repo.NameWithOwner, closed, keep, refs)
	if !yes {
		ok, err := confirmRemoteHeads(targets)
		if err != nil || !ok {
			return err
		}
		keep, err = protectedRemoteBranches(ctx, repo)
		if err != nil {
			return err
		}
	}
	return deleteRemoteHeads(ctx, url, targets, keep)
}

func originRepository(ctx context.Context, url string) (githubRepository, error) {
	var repo githubRepository
	data, err := process.Output(ctx, "gh", "repo", "view", url, "--json", "nameWithOwner,defaultBranchRef,url")
	if err != nil {
		return repo, err
	}
	err = json.Unmarshal([]byte(data), &repo)
	if err != nil {
		return repo, err
	}
	if repo.NameWithOwner == "" || repo.URL == "" || repo.DefaultBranch.Name == "" {
		return repo, errors.New("my branch purge --remote: cannot determine origin's repository and default branch")
	}
	return repo, nil
}

func protectedRemoteBranches(ctx context.Context, repo githubRepository) (map[string]bool, error) {
	open, err := github.Remote(repo.URL).PullRequests(ctx, "open", "headRefName,baseRefName")
	if err != nil {
		return nil, err
	}
	keep, err := branchesToKeep(repo.DefaultBranch.Name, open)
	if err != nil {
		return nil, fmt.Errorf("my branch purge --remote: %w", err)
	}
	return keep, nil
}

func branchesToKeep(defaultName string, open []github.PullRequest) (map[string]bool, error) {
	if len(open) >= github.PullRequestLimit {
		return nil, fmt.Errorf(
			"reached the %d open pull request limit, cannot verify all open branches", github.PullRequestLimit)
	}
	keep := map[string]bool{defaultName: true}
	for _, pr := range open {
		if pr.Head == "" || pr.Base == "" {
			return nil, errors.New("missing head or base of an open pull request")
		}
		keep[pr.Head], keep[pr.Base] = true, true
	}
	return keep, nil
}

func matchingHeads(ownerRepo string, closed []github.PullRequest, keep map[string]bool, refs string) []remoteHead {
	eligible := make(map[remoteHead]bool)
	for _, pr := range closed {
		if pr.HeadRepository.NameWithOwner == ownerRepo && !keep[pr.Head] {
			eligible[remoteHead{pr.Head, pr.HeadOID}] = true
		}
	}
	var targets []remoteHead
	for line := range strings.SplitSeq(refs, "\n") {
		oid, name, found := strings.Cut(line, "\trefs/heads/")
		head := remoteHead{name, oid}
		if found && eligible[head] {
			targets = append(targets, head)
		}
	}
	return targets
}

func confirmRemoteHeads(targets []remoteHead) (bool, error) {
	for _, head := range targets {
		if _, err := fmt.Println("origin/" + head.name); err != nil {
			return false, err
		}
	}
	if _, err := fmt.Printf("%d remote branch(es) matched.\n", len(targets)); err != nil || len(targets) == 0 {
		return false, err
	}
	return process.Confirm("Delete these remote branches? [y/N] ")
}

func deleteRemoteHeads(ctx context.Context, url string, targets []remoteHead, keep map[string]bool) error {
	for _, head := range targets {
		if keep[head.name] {
			continue
		}
		current, err := originPushURL(ctx)
		if err != nil {
			return err
		}
		if current != url {
			return errors.New("my branch purge --remote: origin's push URL changed, refusing to delete")
		}
		ref := "refs/heads/" + head.name
		err = process.Run(ctx, "git", "push", "--force-with-lease="+ref+":"+head.oid, "origin", ":"+ref)
		if err != nil {
			return err
		}
	}
	return nil
}
