package github

import (
	"context"
	"encoding/json"
	"fmt"
	"slices"
	"strconv"

	"github.com/her0e1c1/dotfiles/my/internal/process"
)

const PullRequestLimit = 1000

type PullRequest struct {
	Number         int    `json:"number"`
	Title          string `json:"title"`
	Head           string `json:"headRefName"`
	HeadOID        string `json:"headRefOid"`
	Base           string `json:"baseRefName"`
	HeadRepository struct {
		NameWithOwner string `json:"nameWithOwner"`
	} `json:"headRepository"`
}

type Repository struct {
	command []string
}

func Checkout() Repository {
	return Repository{[]string{"env", "-u", "GH_REPO", "gh", "pr", "list"}}
}

func Default() Repository {
	return Repository{[]string{"gh", "pr", "list"}}
}

func Remote(url string) Repository {
	return Repository{[]string{"gh", "pr", "list", "--repo", url}}
}

func (r Repository) PullRequests(ctx context.Context, state, fields string, flags ...string) ([]PullRequest, error) {
	args := slices.Concat(r.command[1:], []string{"--state", state}, flags,
		[]string{"--limit", strconv.Itoa(PullRequestLimit), "--json", fields})
	data, err := process.Output(ctx, r.command[0], args...)
	if err != nil {
		return nil, err
	}
	var prs []PullRequest
	if err := json.Unmarshal([]byte(data), &prs); err != nil {
		return nil, err
	}
	if prs == nil {
		return nil, fmt.Errorf("missing %s pull request list", state)
	}
	return prs, nil
}
