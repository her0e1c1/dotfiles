package pr

import (
	"bytes"
	"context"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/github"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/her0e1c1/dotfiles/my/internal/tmux"
	"github.com/her0e1c1/dotfiles/my/internal/worktree"
	"github.com/spf13/cobra"
)

const (
	fields      = "number,title,author,isDraft,state,url,statusCheckRollup"
	recentLimit = 100
	openKey     = "ctrl-o"
	preview     = "gh pr view " + picker.ID + "; gh pr checks " + picker.ID
	rowHelp     = `Each row shows the number, CI (❌ failing, ⏳ pending, ✅ passing), draft,
author and title. CI counts only the latest run of each check.`
)

type commands struct {
	pick picker.Picker
	sh   shell.Shell
}

func Command(pick picker.Picker, sh shell.Shell) *cobra.Command {
	c := commands{pick: pick, sh: sh}
	var copyConfig, mine, reviewRequested, session bool
	cmd := &cobra.Command{
		Use:   "pr [flags] [number]",
		Short: "Review, open or list GitHub pull requests",
		Long: `Use gh to check out a pull request with detached HEAD in .worktrees/pr-<number>.
Omit the number to pick from the repository's open PRs in fzf.
` + rowHelp + `
Enter reviews the selection. Ctrl-V toggles a preview with gh pr view and
gh pr checks. Ctrl-O opens the PR in the browser. Ctrl-Y copies its URL.
Use -m or -r to narrow the list. Neither filter takes a PR number.
Run again to enter the existing review without fetching or changing its files.
Use -t to enter the review's tmux session, creating it if needed, instead of
changing directories. my t go lists it with --worktree.
Use -c only for trusted PRs. It copies local settings on creation only.`,
		Example: `  my pr 123
  my pr
  my pr -m
  my pr -r
  my pr -t 123
  my pr 123 -c
  my pr open
  my pr list -a`,
		Args: func(cmd *cobra.Command, args []string) error {
			if len(args) != 0 && (mine || reviewRequested) {
				return errors.New("omit the PR number when using --mine or --review-requested")
			}
			return cobra.MaximumNArgs(1)(cmd, args)
		},
		RunE: func(cmd *cobra.Command, args []string) error {
			ctx := cmd.Context()
			if len(args) != 0 {
				number, err := parseNumber(args[0])
				if err != nil {
					return err
				}
				return c.review(ctx, number, copyConfig, session)
			}
			menu := picker.Plain("Review")
			menu.Keys = []string{openKey, picker.CopyKey}
			menu.Header = "Enter: review   Ctrl-V: preview   Ctrl-O: open   Ctrl-Y: copy"
			return c.choose(ctx, menu, mine, reviewRequested, func(number string) error {
				return c.review(ctx, number, copyConfig, session)
			})
		},
	}
	cmd.Flags().BoolVarP(&copyConfig, "copy-config", "c", false, "Copy .env and mise.local.toml into the new worktree")
	cmd.Flags().BoolVarP(&mine, "mine", "m", false, "List only PRs you authored")
	cmd.Flags().BoolVarP(&reviewRequested, "review-requested", "r", false, "List only PRs awaiting your review")
	cmd.Flags().BoolVarP(&session, "tmux", "t", false, "Enter the review's tmux session instead of changing directories")
	cmd.MarkFlagsMutuallyExclusive("mine", "review-requested")
	cmd.AddCommand(c.openCommand(), listCommand())
	cmd = shell.WithDirectoryOutput(cmd)
	cmd.MarkFlagsMutuallyExclusive("tmux", "ls")
	cmd.MarkFlagsMutuallyExclusive("tmux", "git-status")
	return cmd
}

func (c commands) openCommand() *cobra.Command {
	return &cobra.Command{
		Use:   "open [number]",
		Short: "Open a pull request in the browser",
		Long: `Without a number, open the PR of the current review worktree or branch.
If the branch has no PR, or HEAD is detached outside a review, pick an open PR in fzf.
Enter opens the selection. Ctrl-V toggles a preview. Ctrl-Y copies its URL.`,
		Args: cobra.MaximumNArgs(1),
		RunE: func(cmd *cobra.Command, args []string) error {
			ctx := cmd.Context()
			if len(args) != 0 {
				number, err := parseNumber(args[0])
				if err != nil {
					return err
				}
				return open(ctx, number)
			}
			found, err := openCurrent(ctx)
			if found || err != nil {
				return err
			}
			menu := picker.Plain("Open")
			menu.Keys = []string{picker.CopyKey}
			menu.Header = "Enter: open   Ctrl-V: preview   Ctrl-Y: copy"
			return c.choose(ctx, menu, false, false, func(number string) error { return open(ctx, number) })
		},
	}
}

func listCommand() *cobra.Command {
	var all bool
	cmd := &cobra.Command{
		Use:   "list",
		Short: "Print open pull requests with their CI status",
		Long:  rowHelp + "\nUse -a to add merged and closed PRs, which show their state.",
		Args:  cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error {
			state, limit := "open", github.PullRequestLimit
			if all {
				state, limit = "all", recentLimit
			}
			prs, err := github.Default().PullRequests(cmd.Context(), state, fields, limit)
			if err != nil {
				return err
			}
			for _, row := range rows(prs) {
				if _, err := fmt.Println(row); err != nil {
					return err
				}
			}
			return nil
		},
	}
	cmd.Flags().BoolVarP(&all, "all", "a", false,
		"Include merged and closed PRs, up to the "+strconv.Itoa(recentLimit)+" most recent")
	return cmd
}

func rows(prs []github.PullRequest) []string {
	states := make([]string, len(prs))
	var stateWidth, authorWidth int
	for i := range prs {
		states[i] = state(&prs[i])
		stateWidth = max(stateWidth, len(states[i]))
		authorWidth = max(authorWidth, len(prs[i].Author.Login))
	}
	rows := make([]string, len(prs))
	for i := range prs {
		pr := &prs[i]
		columns := []string{strconv.Itoa(pr.Number), mark(pr.CI())}
		if stateWidth > 0 {
			columns = append(columns, fmt.Sprintf("%-*s", stateWidth, states[i]))
		}
		columns = append(columns, fmt.Sprintf("%-*s", authorWidth, pr.Author.Login), pr.Title)
		rows[i] = strings.Join(columns, "\t")
	}
	return rows
}

func state(pr *github.PullRequest) string {
	var labels []string
	if pr.IsDraft {
		labels = append(labels, "draft")
	}
	if pr.State != "OPEN" {
		labels = append(labels, strings.ToLower(pr.State))
	}
	return strings.Join(labels, " ")
}

func mark(ci github.CI) string {
	switch ci {
	case github.CIPassing:
		return "✅"
	case github.CIPending:
		return "⏳"
	case github.CIFailing:
		return "❌"
	case github.CINone:
	}
	return "  "
}

func (c commands) choose(ctx context.Context, menu *picker.Menu, mine, reviewRequested bool,
	enter func(number string) error,
) error {
	var filter []string
	empty := "my pr: no open pull requests"
	switch {
	case mine:
		filter = []string{"--author", "@me"}
		empty += " authored by you"
	case reviewRequested:
		filter = []string{"--search", "review-requested:@me"}
		empty += " awaiting your review"
	}
	prs, err := github.Default().PullRequests(ctx, "open", fields, github.PullRequestLimit, filter...)
	if err != nil {
		return err
	}
	if len(prs) == 0 {
		return errors.New(empty)
	}
	menu.Preview = picker.Navigation(preview)
	result, err := c.pick.Choose(ctx, rows(prs), menu)
	if err != nil {
		return err
	}
	pr := &prs[result.Indices[0]]
	number := strconv.Itoa(pr.Number)
	switch result.Key {
	case openKey:
		return open(ctx, number)
	case picker.CopyKey:
		return desktop.Copy(ctx, strings.NewReader(pr.URL))
	}
	return enter(number)
}

func parseNumber(number string) (string, error) {
	n, err := strconv.Atoi(number)
	if err != nil || n < 1 || strconv.Itoa(n) != number {
		return "", fmt.Errorf("my pr: expected a positive PR number, got %q", number)
	}
	return number, nil
}

func open(ctx context.Context, number string) error {
	return process.Run(ctx, "gh", "pr", "view", number, "--web")
}

func openCurrent(ctx context.Context) (bool, error) {
	branch, err := git.CurrentBranch(ctx)
	if err != nil {
		return false, err
	}
	if branch == "" {
		number, reviewErr := currentReview(ctx)
		if number == "" || reviewErr != nil {
			return false, reviewErr
		}
		return true, open(ctx, number)
	}
	_, err = process.QuietOutput(ctx, "gh", "pr", "view", "--web")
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

func currentReview(ctx context.Context) (string, error) {
	trees, err := git.ReadWorktrees(ctx)
	if err != nil {
		return "", err
	}
	root, err := git.Root(ctx)
	if err != nil {
		return "", err
	}
	name, ok := strings.CutPrefix(root, filepath.Join(trees[0].Path, ".worktrees", "pr-"))
	if number, err := parseNumber(name); ok && err == nil {
		return number, nil
	}
	return "", nil
}

func (c commands) review(ctx context.Context, number string, copyConfig, session bool) error {
	trees, err := git.ReadWorktrees(ctx)
	if err != nil {
		return err
	}
	dir, err := worktree.PathForBranch(trees[0].Path, "pr-"+number)
	if err != nil {
		return err
	}
	for _, tree := range trees {
		if tree.Path == dir && tree.Branch == "" && !tree.Unavailable {
			return c.enter(ctx, dir, session)
		}
	}
	if err := checkout(ctx, dir, number, copyConfig); err != nil {
		return err
	}
	return c.enter(ctx, dir, session)
}

func (c commands) enter(ctx context.Context, dir string, session bool) error {
	if session {
		return tmux.OpenWorktree(ctx, dir)
	}
	return c.sh.ChangeDirectory(ctx, dir)
}

func checkout(ctx context.Context, dir, number string, copyConfig bool) error {
	if _, err := os.Lstat(dir); !os.IsNotExist(err) {
		return fmt.Errorf("my pr: review path unavailable or already in use: %s", dir)
	}
	if err := worktree.MakeIgnoredParent(ctx, dir); err != nil {
		return err
	}
	if _, err := process.Output(ctx, "gh", "pr", "checkout", number, "--detach", "--worktree", dir); err != nil {
		return err
	}
	if !copyConfig {
		return nil
	}
	root, err := git.Root(ctx)
	if err != nil {
		return err
	}
	return worktree.CopyConfig(root, dir)
}
