package github

import (
	"bytes"
	"context"
	"encoding/json"
	"errors"
	"os"
	"os/exec"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

type RepoInfo struct {
	NameWithOwner string `json:"nameWithOwner"`
	URL           string `json:"url"`
	DefaultBranch struct {
		Name string `json:"name"`
	} `json:"defaultBranchRef"`
}

func ViewRepo(ctx context.Context, url string) (RepoInfo, error) {
	var repo RepoInfo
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

func Open(ctx context.Context, number string) error {
	return process.Run(ctx, "gh", "pr", "view", number, "--web")
}

func OpenCurrent(ctx context.Context) (bool, error) {
	_, err := process.QuietOutput(ctx, "gh", "pr", "view", "--web")
	exit, ok := errors.AsType[*exec.ExitError](err)
	if !ok {
		return true, err
	}
	if bytes.HasPrefix(exit.Stderr, []byte("no pull requests found")) {
		return false, nil
	}
	if _, writeErr := os.Stderr.Write(exit.Stderr); writeErr != nil {
		return true, writeErr
	}
	return true, err
}

func CheckoutPR(ctx context.Context, number, dir string) error {
	_, err := process.Output(ctx, "gh", "pr", "checkout", number, "--detach", "--worktree", dir)
	return err
}
