package worktree

import (
	"context"
	"encoding/json"
	"errors"
	"fmt"

	"github.com/her0e1c1/dotfiles/my/internal/git"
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

func originPushURL(ctx context.Context) (string, error) {
	urls, err := git.OriginPushURLs(ctx)
	if err != nil {
		return "", err
	}
	if len(urls) != 1 {
		return "", errors.New("my worktree purge --remote: expected a single push URL for origin")
	}
	return urls[0], nil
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
		github.PullRequestLimit, "--author", "@me")
	if err != nil {
		return err
	}
	keep, err := protectedRemoteBranches(ctx, repo)
	if err != nil {
		return err
	}
	heads, err := git.RemoteBranches(ctx, url)
	if err != nil {
		return err
	}
	targets := matchingHeads(repo.NameWithOwner, closed, keep, heads)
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
		return repo, errors.New("my worktree purge --remote: cannot determine origin's repository and default branch")
	}
	return repo, nil
}

func protectedRemoteBranches(ctx context.Context, repo githubRepository) (map[string]bool, error) {
	open, err := github.Remote(repo.URL).PullRequests(ctx, "open", "headRefName,baseRefName", github.PullRequestLimit)
	if err != nil {
		return nil, err
	}
	keep, err := branchesToKeep(repo.DefaultBranch.Name, open)
	if err != nil {
		return nil, fmt.Errorf("my worktree purge --remote: %w", err)
	}
	return keep, nil
}

func branchesToKeep(defaultName string, open []github.PullRequest) (map[string]bool, error) {
	if len(open) >= github.PullRequestLimit {
		return nil, fmt.Errorf(
			"reached the %d open pull request limit, cannot verify all open branches", github.PullRequestLimit)
	}
	keep := map[string]bool{defaultName: true}
	for i := range open {
		pr := &open[i]
		if pr.Head == "" || pr.Base == "" {
			return nil, errors.New("missing head or base of an open pull request")
		}
		keep[pr.Head], keep[pr.Base] = true, true
	}
	return keep, nil
}

func matchingHeads(
	ownerRepo string, closed []github.PullRequest, keep map[string]bool, heads []git.RemoteBranch,
) []git.RemoteBranch {
	eligible := make(map[git.RemoteBranch]bool)
	for i := range closed {
		pr := &closed[i]
		if pr.HeadRepository.NameWithOwner == ownerRepo && !keep[pr.Head] {
			eligible[git.RemoteBranch{Name: pr.Head, Head: pr.HeadOID}] = true
		}
	}
	var targets []git.RemoteBranch
	for _, head := range heads {
		if eligible[head] {
			targets = append(targets, head)
		}
	}
	return targets
}

func confirmRemoteHeads(targets []git.RemoteBranch) (bool, error) {
	for _, head := range targets {
		if _, err := fmt.Println("origin/" + head.Name); err != nil {
			return false, err
		}
	}
	if _, err := fmt.Printf("%d remote branch(es) matched.\n", len(targets)); err != nil || len(targets) == 0 {
		return false, err
	}
	return process.Confirm("Delete these remote branches? [y/N] ")
}

func deleteRemoteHeads(ctx context.Context, url string, targets []git.RemoteBranch, keep map[string]bool) error {
	for _, head := range targets {
		if keep[head.Name] {
			continue
		}
		current, err := originPushURL(ctx)
		if err != nil {
			return err
		}
		if current != url {
			return errors.New("my worktree purge --remote: origin's push URL changed, refusing to delete")
		}
		err = git.DeleteOriginBranch(ctx, head)
		if err != nil {
			return err
		}
	}
	return nil
}
