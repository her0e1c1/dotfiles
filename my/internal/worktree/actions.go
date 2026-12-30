package worktree

import (
	"cmp"
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"slices"
	"strconv"
	"strings"
	"sync"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

const (
	worktreeClean       = "clean"
	worktreeUnavailable = "unavailable"
)

type candidate struct {
	git.Worktree

	ignored string
}

type mergedHead struct {
	Branch string `json:"headRefName"`
	Head   string `json:"headRefOid"`
}

type mergedRule func(tree git.Worktree, base string) bool

type operation func(ctx context.Context, trees []git.Worktree, current string) error

func onWorktrees(ctx context.Context, op operation) error {
	current, err := git.Root(ctx)
	if err != nil {
		return err
	}
	trees, err := git.ReadWorktrees(ctx)
	if err != nil {
		return err
	}
	return op(ctx, trees, current)
}

func action(name, short string, op operation) *cobra.Command {
	return &cobra.Command{
		Use: name, Short: short, Args: cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error { return onWorktrees(cmd.Context(), op) },
	}
}

func worktreeStatus(ctx context.Context, tree git.Worktree) (string, string) {
	if tree.Unavailable {
		return worktreeUnavailable, ""
	}
	changes, err := process.QuietOutput(ctx, "git", "-c", "core.quotePath=false", "-C", tree.Path,
		"status", "--porcelain", "--untracked-files=normal", "--ignored", "--ignore-submodules=none")
	if err != nil {
		return worktreeUnavailable, ""
	}
	if tree.Locked {
		return "locked", ""
	}
	var paths []string
	for line := range strings.Lines(changes) {
		path, found := strings.CutPrefix(strings.TrimSuffix(line, "\n"), "!! ")
		if !found {
			return "dirty", ""
		}
		paths = append(paths, path)
	}
	return worktreeClean, strings.Join(paths, ", ")
}

func mergedIntoBaseOrPullRequest(ctx context.Context) mergedRule {
	pullRequests := sync.OnceValue(func() []mergedHead {
		heads, err := mergedPullRequests(ctx)
		if err != nil {
			process.Report(fmt.Errorf(
				"my worktree clean: cannot read merged pull requests, checking only the main worktree HEAD: %w", err))
		}
		return heads
	})
	return func(tree git.Worktree, base string) bool {
		return exec.CommandContext(ctx, "git", "merge-base", "--is-ancestor", tree.Head, base).Run() == nil ||
			slices.Contains(pullRequests(), mergedHead{Branch: tree.Branch, Head: tree.Head})
	}
}

func mergedPullRequests(ctx context.Context) ([]mergedHead, error) {
	data, err := process.Output(ctx, "env", "-u", "GH_REPO", "gh", "pr", "list", "--state", "merged",
		"--limit", strconv.Itoa(git.PullRequestLimit), "--json", "headRefName,headRefOid")
	if err != nil {
		return nil, err
	}
	var heads []mergedHead
	err = json.Unmarshal([]byte(data), &heads)
	return heads, err
}

func row(tree git.Worktree, current, status string) string {
	marker := " "
	if tree.Path == current {
		marker = "*"
	}
	return fmt.Sprintf("%s %s\t%s\t%q", marker, cmp.Or(tree.Branch, "(detached)"), status, tree.Path)
}

func removable(tree git.Worktree, status string, trees []git.Worktree) bool {
	return tree.Path != trees[0].Path && tree.Branch != "" && status == worktreeClean &&
		!git.ContainsWorktree(tree.Path, trees)
}

func listWorktrees(ctx context.Context, trees []git.Worktree, current string) error {
	rows, err := git.ReadInOrder(ctx, trees, func(tree git.Worktree) (string, error) {
		subject, err := process.QuietOutput(ctx, "git", "log", "-1", "--format=%h %s", tree.Head)
		if err != nil {
			subject = ""
		}
		status, _ := worktreeStatus(ctx, tree)
		return row(tree, current, status) + "\t" + subject, nil
	})
	if err != nil {
		return err
	}
	for _, row := range rows {
		if _, err := fmt.Println(row); err != nil {
			return err
		}
	}
	return nil
}

func enterOtherWorktree(ctx context.Context, trees []git.Worktree, current string) error {
	selected, err := pickWorktrees(ctx, trees, current, "cd",
		func(git.Worktree, string) bool { return true }, "--no-multi")
	if err != nil || len(selected) == 0 {
		return err
	}
	return shell.ChangeDirectory(ctx, selected[0].Path)
}

func removePickedWorktrees(ctx context.Context, trees []git.Worktree, current string) error {
	selected, err := pickWorktrees(ctx, trees, current, "rm", func(tree git.Worktree, status string) bool {
		return removable(tree, status, trees)
	}, "--multi", "--header", fzf.MarkHeader)
	if err != nil || len(selected) == 0 {
		return err
	}
	return removeWorktrees(ctx, selected, current, nil)
}

func cleanWorktrees(ctx context.Context, trees []git.Worktree, current string) error {
	merged := mergedIntoBaseOrPullRequest(ctx)
	selected, _, err := eligibleWorktrees(ctx, trees, current, func(tree git.Worktree, status string) bool {
		return removable(tree, status, trees) && merged(tree, trees[0].Head)
	})
	if err != nil || len(selected) == 0 {
		return err
	}
	return removeWorktrees(ctx, selected, current, merged)
}

func eligibleWorktrees(
	ctx context.Context, trees []git.Worktree, current string, eligible func(tree git.Worktree, status string) bool,
) ([]candidate, []string, error) {
	var choices []candidate
	var rows []string
	for _, tree := range trees {
		status, ignored := worktreeStatus(ctx, tree)
		if tree.Path != current && status != worktreeUnavailable && eligible(tree, status) {
			choices = append(choices, candidate{Worktree: tree, ignored: ignored})
			rows = append(rows, row(tree, current, status))
		}
	}
	if len(rows) == 0 {
		_, err := fmt.Fprintln(os.Stderr, "No eligible worktrees.")
		return nil, nil, err
	}
	return choices, rows, nil
}

func pickWorktrees(
	ctx context.Context, trees []git.Worktree, current, action string,
	eligible func(tree git.Worktree, status string) bool, options ...string,
) ([]candidate, error) {
	choices, rows, err := eligibleWorktrees(ctx, trees, current, eligible)
	if err != nil || len(rows) == 0 {
		return nil, err
	}
	indices, err := fzf.PickIndices(ctx, rows, "worktree "+action, nil, options...)
	if err != nil {
		return nil, err
	}
	return fzf.ValuesAt(choices, indices), nil
}

func purgeWorktrees(ctx context.Context, trees []git.Worktree, current string) error {
	var targets []git.Worktree
	for _, tree := range trees[1:] {
		if purgeable(ctx, tree, trees, current) {
			targets = append(targets, tree)
		}
	}
	if len(targets) == 0 {
		_, err := fmt.Println("No secondary worktrees to purge.")
		return err
	}
	if err := confirmPurge(targets); err != nil {
		return err
	}
	for _, tree := range targets {
		latest, err := git.ReadWorktrees(ctx)
		if err != nil {
			return err
		}
		if !slices.Contains(latest[1:], tree) || !purgeable(ctx, tree, latest, current) {
			return fmt.Errorf("my worktree: worktree changed, refusing to purge %q", tree.Path)
		}
		if err := process.Run(ctx, "git", "worktree", "remove", "--force", "--", tree.Path); err != nil {
			return err
		}
	}
	return nil
}

func confirmPurge(targets []git.Worktree) error {
	if _, err := fmt.Println("Secondary worktrees to purge:"); err != nil {
		return err
	}
	for _, tree := range targets {
		if _, err := fmt.Printf("- %q\n", tree.Path); err != nil {
			return err
		}
	}
	ok, err := process.Confirm(
		"Local changes, untracked files and ignored files will be lost.\nPurge these worktrees? [y/N] ")
	if err != nil {
		return err
	}
	if !ok {
		return errors.New("Cancelled.")
	}
	return nil
}

func purgeable(ctx context.Context, tree git.Worktree, trees []git.Worktree, current string) bool {
	if tree.Locked || tree.Unavailable || fsutil.SameDirectory(tree.Path, trees[0].Path) ||
		fsutil.SameDirectory(tree.Path, current) || git.ContainsWorktree(tree.Path, trees) {
		return false
	}
	root, err := git.QuietRootAt(ctx, tree.Path)
	if err != nil || !fsutil.SameDirectory(root, tree.Path) {
		return false
	}
	status, _ := worktreeStatus(ctx, tree)
	return status != worktreeUnavailable
}

func removeWorktrees(ctx context.Context, selected []candidate, current string, merged mergedRule) error {
	var prompt strings.Builder
	for _, tree := range selected {
		prompt.WriteString(row(tree.Worktree, current, worktreeClean) + "\n")
		if tree.ignored != "" {
			prompt.WriteString("    Ignored files that will be deleted: " + tree.ignored + "\n")
		}
	}
	ok, err := process.Confirm(prompt.String() + "Remove these worktrees and keep branches? [y/N] ")
	if err != nil || !ok {
		return err
	}
	for _, tree := range selected {
		if err := remove(ctx, tree, merged); err != nil {
			return err
		}
	}
	return nil
}

func remove(ctx context.Context, tree candidate, merged mergedRule) error {
	latest, err := git.ReadWorktrees(ctx)
	if err != nil {
		return err
	}
	if merged != nil && !merged(tree.Worktree, "main-worktree/HEAD") {
		return fmt.Errorf("my worktree: %s is no longer merged", tree.Branch)
	}
	status, ignored := worktreeStatus(ctx, tree.Worktree)
	if !slices.Contains(latest, tree.Worktree) || !removable(tree.Worktree, status, latest) || ignored != tree.ignored {
		return fmt.Errorf("my worktree: worktree changed, refusing to remove %q", tree.Path)
	}
	return process.Run(ctx, "git", "worktree", "remove", "--", tree.Path)
}
