package worktree

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

func (c commands) prCommand() *cobra.Command {
	var copyConfig, mine, reviewRequested bool
	cmd := &cobra.Command{
		Use:   "pr [number]",
		Short: "Review a GitHub pull request in a separate worktree",
		Long: `Use gh to check out a pull request with detached HEAD in .worktrees/pr-<number>.
Omit the number to pick from the repository's open PRs in fzf.
Use -m or -r to narrow the list. Neither filter takes a PR number.
Run again to enter the existing review without fetching or changing its files.
Use -c only for trusted PRs. It copies local settings on creation only.`,
		Example: `  my w pr 123
  my w pr
  my w pr -m
  my w pr -r
  my w pr 123 -c`,
		Args: func(cmd *cobra.Command, args []string) error {
			if len(args) != 0 && (mine || reviewRequested) {
				return errors.New("omit the PR number when using --mine or --review-requested")
			}
			return cobra.MaximumNArgs(1)(cmd, args)
		},
		RunE: func(cmd *cobra.Command, args []string) error {
			ctx := cmd.Context()
			trees, err := git.ReadWorktrees(ctx)
			if err != nil {
				return err
			}
			number, err := c.reviewNumber(ctx, args, mine, reviewRequested)
			if err != nil || number == "" {
				return err
			}
			return enterReview(ctx, trees, number, copyConfig)
		},
	}
	cmd.Flags().BoolVarP(&copyConfig, "copy-config", "c", false, "Copy .env and mise.local.toml into the new worktree")
	cmd.Flags().BoolVarP(&mine, "mine", "m", false, "List only PRs you authored")
	cmd.Flags().BoolVarP(&reviewRequested, "review-requested", "r", false, "List only PRs awaiting your review")
	cmd.MarkFlagsMutuallyExclusive("mine", "review-requested")
	return cmd
}

func (c commands) reviewNumber(ctx context.Context, args []string, mine, reviewRequested bool) (string, error) {
	if len(args) != 0 {
		return parsePRNumber(args[0])
	}
	listArgs := []string{"pr", "list", "--state", "open"}
	empty := "my worktree pr: no open pull requests"
	switch {
	case mine:
		listArgs = append(listArgs, "--author", "@me")
		empty += " authored by you"
	case reviewRequested:
		listArgs = append(listArgs, "--search", "review-requested:@me")
		empty += " awaiting your review"
	}
	listArgs = append(listArgs,
		"--limit", strconv.Itoa(git.PullRequestLimit), "--json", "number,title", "--jq", ".[] | [.number, .title] | @tsv")
	data, err := process.Output(ctx, "gh", listArgs...)
	if err != nil {
		return "", err
	}
	if data == "" {
		return "", errors.New(empty)
	}
	rows := strings.Split(data, "\n")
	row, err := picker.One(ctx, c.pick, picker.Strings(rows), picker.Plain("Review"))
	if picker.Canceled(err) {
		return "", nil
	}
	if err != nil {
		return "", err
	}
	number, _, _ := strings.Cut(row, "\t")
	return parsePRNumber(number)
}

func parsePRNumber(number string) (string, error) {
	n, err := strconv.Atoi(number)
	if err != nil || n < 1 || strconv.Itoa(n) != number {
		return "", fmt.Errorf("my worktree pr: expected a positive PR number, got %q", number)
	}
	return number, nil
}

func enterReview(ctx context.Context, trees []git.Worktree, number string, copyConfig bool) error {
	dir, err := pathForBranch(trees[0].Path, "pr-"+number)
	if err != nil {
		return err
	}
	for _, tree := range trees {
		if tree.Path == dir && tree.Branch == "" && !tree.Unavailable {
			return shell.ChangeDirectory(ctx, dir)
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
	return shell.ChangeDirectory(ctx, dir)
}

func checkoutReview(ctx context.Context, dir, number string) error {
	if _, err := os.Lstat(dir); !os.IsNotExist(err) {
		return fmt.Errorf("my worktree pr: review path unavailable or already in use: %s", dir)
	}
	if err := os.MkdirAll(filepath.Dir(dir), 0o700); err != nil {
		return err
	}
	_, err := process.Output(ctx, "gh", "pr", "checkout", number, "--detach", "--worktree", dir)
	return err
}
