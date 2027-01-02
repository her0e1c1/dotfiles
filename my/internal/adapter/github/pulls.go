package github

import (
	"context"
	"encoding/json"
	"fmt"
	"slices"
	"strconv"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/util/process"
)

const PullRequestLimit = 1000

type ListFilter string

const (
	ListOpen   ListFilter = "open"
	ListClosed ListFilter = "closed"
	ListMerged ListFilter = "merged"
	ListAll    ListFilter = "all"
)

type PullRequestState string

const PullRequestOpen PullRequestState = "OPEN"

type CheckStatus string

const CheckCompleted CheckStatus = "COMPLETED"

type CheckResult string

const (
	CheckFailure        CheckResult = "FAILURE"
	CheckError          CheckResult = "ERROR"
	CheckTimedOut       CheckResult = "TIMED_OUT"
	CheckCancelled      CheckResult = "CANCELLED"
	CheckActionRequired CheckResult = "ACTION_REQUIRED"
	CheckStartupFailure CheckResult = "STARTUP_FAILURE"
	CheckPending        CheckResult = "PENDING"
	CheckExpected       CheckResult = "EXPECTED"
)

type PullRequest struct {
	Number         int    `json:"number"`
	Title          string `json:"title"`
	Head           string `json:"headRefName"`
	HeadOID        string `json:"headRefOid"`
	Base           string `json:"baseRefName"`
	HeadRepository struct {
		NameWithOwner string `json:"nameWithOwner"`
	} `json:"headRepository"`
	Author struct {
		Login string `json:"login"`
	} `json:"author"`
	IsDraft bool             `json:"isDraft"`
	State   PullRequestState `json:"state"`
	URL     string           `json:"url"`
	Checks  []Check          `json:"statusCheckRollup"`
}

type Check struct {
	WorkflowName string      `json:"workflowName"`
	Name         string      `json:"name"`
	Context      string      `json:"context"`
	Status       CheckStatus `json:"status"`
	Conclusion   CheckResult `json:"conclusion"`
	State        CheckResult `json:"state"`
	StartedAt    time.Time   `json:"startedAt"`
}

type CI int

const (
	CINone CI = iota
	CIPassing
	CIPending
	CIFailing
)

func (pr *PullRequest) CI() CI {
	type key struct{ workflow, name, context string }
	latest := make(map[key]*Check, len(pr.Checks))
	for i := range pr.Checks {
		check := &pr.Checks[i]
		k := key{check.WorkflowName, check.Name, check.Context}
		if seen, ok := latest[k]; !ok || !seen.StartedAt.After(check.StartedAt) {
			latest[k] = check
		}
	}
	ci := CINone
	for _, check := range latest {
		ci = max(ci, check.ci())
	}
	return ci
}

func (c *Check) ci() CI {
	result := c.State
	if c.Context == "" {
		if c.Status != CheckCompleted {
			return CIPending
		}
		result = c.Conclusion
	}
	switch result {
	case CheckFailure, CheckError, CheckTimedOut, CheckCancelled, CheckActionRequired, CheckStartupFailure:
		return CIFailing
	case CheckPending, CheckExpected:
		return CIPending
	}
	return CIPassing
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

func (r Repository) PullRequests(
	ctx context.Context, filter ListFilter, fields string, limit int, flags ...string,
) ([]PullRequest, error) {
	args := slices.Concat(r.command[1:], []string{"--state", string(filter)}, flags,
		[]string{"--limit", strconv.Itoa(limit), "--json", fields})
	data, err := process.Output(ctx, r.command[0], args...)
	if err != nil {
		return nil, err
	}
	var prs []PullRequest
	if err := json.Unmarshal([]byte(data), &prs); err != nil {
		return nil, err
	}
	if prs == nil {
		return nil, fmt.Errorf("missing %s pull request list", filter)
	}
	return prs, nil
}

func PullRequestPreview(id string) string { return "gh pr view " + id + "; gh pr checks " + id }
