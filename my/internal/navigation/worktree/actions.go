package worktree

import (
	"cmp"
	"context"
	"fmt"
	"os"
	"os/exec"
	"slices"
	"strings"
	"sync"

	"github.com/her0e1c1/dotfiles/my/internal/list"

	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/github"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"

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
	pullRequests := sync.OnceValue(func() []github.PullRequest {
		prs, err := github.Checkout().PullRequests(ctx, "merged", "headRefName,headRefOid", github.PullRequestLimit)
		if err != nil {
			process.Report(fmt.Errorf(
				"my worktree clean: cannot read merged pull requests, checking only the main worktree HEAD: %w", err))
		}
		return prs
	})
	return func(tree git.Worktree, base string) bool {
		return exec.CommandContext(ctx, "git", "merge-base", "--is-ancestor", tree.Head, base).Run() == nil ||
			slices.ContainsFunc(pullRequests(), func(pr github.PullRequest) bool {
				return pr.Head == tree.Branch && pr.HeadOID == tree.Head
			})
	}
}

type table struct {
	trees             []git.Worktree
	current           string
	statuses, commits []string
}

func (t *table) Header() []string {
	header := []string{list.Mark(false, "BRANCH"), "STATUS", "PATH"}
	if t.commits != nil {
		header = append(header, "COMMIT")
	}
	return header
}

func (t *table) Rows() [][]string {
	rows := make([][]string, len(t.trees))
	for i, tree := range t.trees {
		rows[i] = []string{
			list.Mark(tree.Path == t.current, cmp.Or(tree.Branch, "(detached)")), t.statuses[i], tree.Path,
		}
		if t.commits != nil {
			rows[i] = append(rows[i], t.commits[i])
		}
	}
	return rows
}

func removable(ctx context.Context, tree git.Worktree, status string, trees []git.Worktree, current string) bool {
	return tree.Branch != "" && status == worktreeClean && git.Removable(ctx, tree, trees, current)
}

func listWorktrees(ctx context.Context, trees []git.Worktree, current string) error {
	described, err := git.ReadInOrder(ctx, trees, func(tree git.Worktree) ([2]string, error) {
		subject, err := process.QuietOutput(ctx, "git", "log", "-1", "--format=%h %s", tree.Head)
		if err != nil {
			subject = ""
		}
		status, _ := worktreeStatus(ctx, tree)
		return [2]string{status, subject}, nil
	})
	if err != nil {
		return err
	}
	shown := table{trees: trees, current: current, statuses: nil, commits: []string{}}
	for _, d := range described {
		shown.statuses = append(shown.statuses, d[0])
		shown.commits = append(shown.commits, d[1])
	}
	return list.Write(os.Stdout, &shown)
}

func (c commands) enterOtherWorktree(ctx context.Context, trees []git.Worktree, current string) error {
	choices, header, rows, err := eligibleWorktrees(ctx, trees, current,
		func(git.Worktree, string) bool { return true })
	if err != nil || len(rows) == 0 {
		return err
	}
	menu := picker.History("worktree go", nil)
	menu.Header = header
	index, err := c.pick.Index(ctx, rows, menu)
	if err != nil {
		return err
	}
	return c.sh.ChangeDirectory(ctx, choices[index].Path)
}

func removeNamedWorktree(name string) operation {
	return func(ctx context.Context, trees []git.Worktree, current string) error {
		for _, tree := range trees {
			if tree.Branch == "" || tree.Branch != name {
				continue
			}
			status, ignored := worktreeStatus(ctx, tree)
			if !removable(ctx, tree, status, trees, current) {
				return fmt.Errorf("my worktree rm: cannot remove protected or changed worktree %q", name)
			}
			return removeWorktrees(ctx, []candidate{{Worktree: tree, ignored: ignored}}, current, nil)
		}
		return fmt.Errorf("my worktree rm: no worktree for branch %q", name)
	}
}

func (c commands) removePickedWorktrees(ctx context.Context, trees []git.Worktree, current string) error {
	choices, header, rows, err := eligibleWorktrees(ctx, trees, current, func(tree git.Worktree, status string) bool {
		return removable(ctx, tree, status, trees, current)
	})
	if err != nil || len(rows) == 0 {
		return err
	}
	menu := picker.History("worktree rm", nil)
	menu.Header = picker.MarkHeader + "\n" + header
	indices, err := c.pick.Indices(ctx, rows, menu)
	if err != nil {
		return err
	}
	selected := make([]candidate, len(indices))
	for i, index := range indices {
		selected[i] = choices[index]
	}
	return removeWorktrees(ctx, selected, current, nil)
}

func cleanWorktrees(ctx context.Context, trees []git.Worktree, current string) error {
	merged := mergedIntoBaseOrPullRequest(ctx)
	selected, _, _, err := eligibleWorktrees(ctx, trees, current, func(tree git.Worktree, status string) bool {
		return removable(ctx, tree, status, trees, current) && merged(tree, trees[0].Head)
	})
	if err != nil || len(selected) == 0 {
		return err
	}
	return removeWorktrees(ctx, selected, current, merged)
}

func eligibleWorktrees(
	ctx context.Context, trees []git.Worktree, current string, eligible func(tree git.Worktree, status string) bool,
) ([]candidate, string, []string, error) {
	var choices []candidate
	shown := table{trees: nil, current: current, statuses: nil, commits: nil}
	for _, tree := range trees {
		status, ignored := worktreeStatus(ctx, tree)
		if tree.Path != current && status != worktreeUnavailable && eligible(tree, status) {
			choices = append(choices, candidate{Worktree: tree, ignored: ignored})
			shown.trees = append(shown.trees, tree)
			shown.statuses = append(shown.statuses, status)
		}
	}
	if len(choices) == 0 {
		_, err := fmt.Fprintln(os.Stderr, "No eligible worktrees.")
		return nil, "", nil, err
	}
	header, rows := list.Format(&shown)
	return choices, header, rows, nil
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
	ok, err := confirmPurge(targets)
	if err != nil || !ok {
		return err
	}
	return process.Each(ctx, targets, func(tree git.Worktree) error {
		return git.RemoveWorktree(ctx, tree, current, true)
	})
}

func confirmPurge(targets []git.Worktree) (bool, error) {
	if _, err := fmt.Println("Secondary worktrees to purge:"); err != nil {
		return false, err
	}
	for _, tree := range targets {
		if _, err := fmt.Printf("- %q\n", tree.Path); err != nil {
			return false, err
		}
	}
	return process.Confirm(
		"Local changes, untracked files and ignored files will be lost.\nPurge these worktrees? [y/N] ")
}

func purgeable(ctx context.Context, tree git.Worktree, trees []git.Worktree, current string) bool {
	if !git.Removable(ctx, tree, trees, current) {
		return false
	}
	status, _ := worktreeStatus(ctx, tree)
	return status != worktreeUnavailable
}

func removeWorktrees(ctx context.Context, selected []candidate, current string, merged mergedRule) error {
	shown := table{trees: nil, current: current, statuses: nil, commits: nil}
	for _, tree := range selected {
		shown.trees = append(shown.trees, tree.Worktree)
		shown.statuses = append(shown.statuses, worktreeClean)
	}
	header, rows := list.Format(&shown)
	var prompt strings.Builder
	prompt.WriteString(header + "\n")
	for i, tree := range selected {
		prompt.WriteString(rows[i] + "\n")
		if tree.ignored != "" {
			prompt.WriteString("    Ignored files that will be deleted: " + tree.ignored + "\n")
		}
	}
	ok, err := process.Confirm(prompt.String() + "Remove these worktrees and keep branches? [y/N] ")
	if err != nil || !ok {
		return err
	}
	return process.Each(ctx, selected, func(tree candidate) error {
		return remove(ctx, tree, current, merged)
	})
}

func remove(ctx context.Context, tree candidate, current string, merged mergedRule) error {
	if merged != nil && !merged(tree.Worktree, "main-worktree/HEAD") {
		return fmt.Errorf("my worktree: %s is no longer merged", tree.Branch)
	}
	status, ignored := worktreeStatus(ctx, tree.Worktree)
	if status != worktreeClean || ignored != tree.ignored {
		return fmt.Errorf("my worktree: worktree changed, refusing to remove %q", tree.Path)
	}
	return git.RemoveWorktree(ctx, tree.Worktree, current, false)
}
