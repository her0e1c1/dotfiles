package worktree

import (
	"context"
	"errors"
	"fmt"
	"os"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/github"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
)

func (c commands) review(ctx context.Context, args []string, mine, requested, copyConfig bool) error {
	trees, err := git.ReadWorktrees(ctx)
	if err != nil {
		return err
	}
	number, err := c.reviewNumber(ctx, args, mine, requested)
	if err != nil {
		return err
	}
	return c.enterReview(ctx, trees, number, copyConfig)
}

func (c commands) reviewNumber(ctx context.Context, args []string, mine, reviewRequested bool) (string, error) {
	if len(args) != 0 {
		return parsePRNumber(args[0])
	}
	var filter []string
	empty := "my worktree go --pr: no open pull requests"
	switch {
	case mine:
		filter = []string{"--author", "@me"}
		empty += " authored by you"
	case reviewRequested:
		filter = []string{"--search", "review-requested:@me"}
		empty += " awaiting your review"
	}
	prs, err := github.Default().PullRequests(ctx, "open", "number,title", filter...)
	if err != nil {
		return "", err
	}
	if len(prs) == 0 {
		return "", errors.New(empty)
	}
	rows := make([]string, len(prs))
	for i, pr := range prs {
		rows[i] = strconv.Itoa(pr.Number) + "\t" + pr.Title
	}
	row, err := c.pick.One(ctx, rows, picker.Plain("Review"))
	if err != nil {
		return "", err
	}
	number, _, _ := strings.Cut(row, "\t")
	return parsePRNumber(number)
}

func parsePRNumber(number string) (string, error) {
	n, err := strconv.Atoi(number)
	if err != nil || n < 1 || strconv.Itoa(n) != number {
		return "", fmt.Errorf("my worktree go --pr: expected a positive PR number, got %q", number)
	}
	return number, nil
}

func (c commands) enterReview(ctx context.Context, trees []git.Worktree, number string, copyConfig bool) error {
	dir, err := pathForBranch(trees[0].Path, "pr-"+number)
	if err != nil {
		return err
	}
	for _, tree := range trees {
		if tree.Path == dir && tree.Branch == "" && !tree.Unavailable {
			return c.sh.ChangeDirectory(ctx, dir)
		}
	}
	if err := checkoutReview(ctx, dir, number); err != nil {
		return err
	}
	if copyConfig {
		root, err := git.Root(ctx)
		if err != nil {
			return err
		}
		if err := copyWorktreeConfig(root, dir); err != nil {
			return err
		}
	}
	return c.sh.ChangeDirectory(ctx, dir)
}

func checkoutReview(ctx context.Context, dir, number string) error {
	if _, err := os.Lstat(dir); !os.IsNotExist(err) {
		return fmt.Errorf("my worktree go --pr: review path unavailable or already in use: %s", dir)
	}
	if err := makeIgnoredParent(ctx, dir); err != nil {
		return err
	}
	_, err := process.Output(ctx, "gh", "pr", "checkout", number, "--detach", "--worktree", dir)
	return err
}
