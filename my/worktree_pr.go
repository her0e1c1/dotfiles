package main

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"strconv"
	"strings"

	"github.com/spf13/cobra"
)

func worktreePRCommand() *cobra.Command {
	var copyConfig bool
	cmd := &cobra.Command{
		Use:   "pr [number]",
		Short: "Review a GitHub pull request in a separate worktree",
		Long: `Use gh to check out a pull request with detached HEAD in .worktrees/pr-<number>.
Omit the number to pick an open PR requesting your review in fzf.
Run again to enter the existing review without fetching or changing its files.
Use -c only for trusted PRs. It copies local settings on creation only.`,
		Example: `  my wt pr 123
  my wt pr
  my wt pr 123 -c`,
		Args: cobra.MaximumNArgs(1),
		RunE: func(cmd *cobra.Command, args []string) error {
			ctx := cmd.Context()
			trees, err := readWorktrees(ctx)
			if err != nil {
				return err
			}
			number, err := reviewNumber(ctx, args)
			if err != nil || number == "" {
				return err
			}
			return enterReview(ctx, trees, number, copyConfig)
		},
	}
	cmd.Flags().BoolVarP(&copyConfig, "copy-config", "c", false, "Copy .env and mise.local.toml into the new worktree")
	return cmd
}

func reviewNumber(ctx context.Context, args []string) (string, error) {
	if len(args) != 0 {
		return parsePRNumber(args[0])
	}
	data, err := output(ctx, "gh", "pr", "list", "--state", "open", "--search", "review-requested:@me",
		"--limit", strconv.Itoa(pullRequestLimit), "--json", "number,title", "--jq", ".[] | [.number, .title] | @tsv")
	if err != nil {
		return "", err
	}
	if data == "" {
		return "", errors.New("my wt pr: no open pull requests awaiting your review")
	}
	rows := strings.Split(data, "\n")
	i, err := pickIndex(ctx, rows, "Review")
	if err != nil || i < 0 {
		return "", err
	}
	number, _, _ := strings.Cut(rows[i], "\t")
	return parsePRNumber(number)
}

func parsePRNumber(number string) (string, error) {
	n, err := strconv.Atoi(number)
	if err != nil || n < 1 || strconv.Itoa(n) != number {
		return "", fmt.Errorf("my wt pr: expected a positive PR number, got %q", number)
	}
	return number, nil
}

func enterReview(ctx context.Context, trees []worktree, number string, copyConfig bool) error {
	dir, err := worktreePath(trees[0].path, "pr-"+number)
	if err != nil {
		return err
	}
	for _, tree := range trees {
		if tree.path == dir && tree.branch == "" && !tree.unavailable {
			return changeDirectory(dir, false)
		}
	}
	if err := checkoutReview(ctx, dir, number); err != nil {
		return err
	}
	if copyConfig {
		root, err := output(ctx, "git", "rev-parse", "--show-toplevel")
		if err != nil {
			return err
		}
		if err := copyWorktreeConfig(root, dir); err != nil {
			return err
		}
	}
	return changeDirectory(dir, false)
}

func checkoutReview(ctx context.Context, dir, number string) error {
	if _, err := os.Lstat(dir); !os.IsNotExist(err) {
		return fmt.Errorf("my wt pr: review path unavailable or already in use: %s", dir)
	}
	if err := os.MkdirAll(filepath.Dir(dir), 0o700); err != nil {
		return err
	}
	_, err := output(ctx, "gh", "pr", "checkout", number, "--detach", "--worktree", dir)
	return err
}
