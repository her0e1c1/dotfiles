package main

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"slices"
	"strings"

	"github.com/spf13/cobra"
)

const (
	worktreeClean       = "clean"
	worktreeUnavailable = "unavailable"
)

type worktreeOperation func(ctx context.Context, trees []worktree, current string) error

func onWorktrees(ctx context.Context, operation worktreeOperation) error {
	current, err := output(ctx, "git", "rev-parse", "--show-toplevel")
	if err != nil {
		return err
	}
	trees, err := readWorktrees(ctx)
	if err != nil {
		return err
	}
	return operation(ctx, trees, current)
}

func worktreeAction(name, short string, operation worktreeOperation) *cobra.Command {
	return &cobra.Command{
		Use: name, Short: short, Args: cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error { return onWorktrees(cmd.Context(), operation) },
	}
}

type worktree struct {
	path, branch, head  string
	locked, unavailable bool
}

func readWorktrees(ctx context.Context) ([]worktree, error) {
	data, err := output(ctx, "git", "worktree", "list", "--porcelain", "-z")
	if err != nil {
		return nil, err
	}
	trees := parseWorktrees(data)
	if len(trees) == 0 {
		return nil, errors.New("my worktree: no worktrees found")
	}
	return trees, nil
}

func parseWorktrees(data string) []worktree {
	var trees []worktree
	for block := range strings.SplitSeq(data, "\x00\x00") {
		var tree worktree
		for field := range strings.SplitSeq(block, "\x00") {
			key, value, _ := strings.Cut(field, " ")
			switch key {
			case "worktree":
				tree.path = value
			case "HEAD":
				tree.head = value
			case "branch":
				tree.branch = strings.TrimPrefix(value, "refs/heads/")
			case "locked":
				tree.locked = true
			case "bare", "prunable":
				tree.unavailable = true
			}
		}
		if tree.path != "" {
			trees = append(trees, tree)
		}
	}
	return trees
}

func (tree worktree) status(ctx context.Context) string {
	if tree.unavailable {
		return worktreeUnavailable
	}
	changes, err := quietOutput(ctx, "git", "-C", tree.path, "status", "--porcelain",
		"--untracked-files=normal", "--ignored", "--ignore-submodules=none")
	switch {
	case err != nil:
		return worktreeUnavailable
	case tree.locked:
		return "locked"
	case changes != "":
		return "dirty"
	default:
		return worktreeClean
	}
}

func (tree worktree) merged(ctx context.Context, base string) bool {
	return exec.CommandContext(ctx, "git", "merge-base", "--is-ancestor", tree.head, base).Run() == nil
}

func (tree worktree) row(current, status string) string {
	marker := " "
	if tree.path == current {
		marker = "*"
	}
	return fmt.Sprintf("%s %s\t%s\t%q", marker, cmp.Or(tree.branch, "(detached)"), status, tree.path)
}

func (tree worktree) removable(status string, main worktree) bool {
	return tree.path != main.path && tree.branch != "" && status == worktreeClean
}

func listWorktrees(ctx context.Context, trees []worktree, current string) error {
	rows, err := readGitInOrder(ctx, trees, func(tree worktree) (string, error) {
		subject, err := quietOutput(ctx, "git", "log", "-1", "--format=%h %s", tree.head)
		if err != nil {
			subject = ""
		}
		return tree.row(current, tree.status(ctx)) + "\t" + subject, nil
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

func enterOtherWorktree(ctx context.Context, trees []worktree, current string) error {
	selected, err := pickWorktrees(ctx, trees, current, "cd",
		func(worktree, string) bool { return true }, "--no-multi")
	if err != nil || len(selected) == 0 {
		return err
	}
	return changeDirectory(selected[0].path, false)
}

func removePickedWorktrees(ctx context.Context, trees []worktree, current string) error {
	selected, err := pickWorktrees(ctx, trees, current, "rm", func(tree worktree, status string) bool {
		return tree.removable(status, trees[0])
	}, "--multi", "--header", markHeader)
	if err != nil || len(selected) == 0 {
		return err
	}
	return removeWorktrees(ctx, selected, current, false)
}

func cleanWorktrees(ctx context.Context, trees []worktree, current string) error {
	merged, _, err := eligibleWorktrees(ctx, trees, current, func(tree worktree, status string) bool {
		return tree.removable(status, trees[0]) && tree.merged(ctx, trees[0].head)
	})
	if err != nil || len(merged) == 0 {
		return err
	}
	return removeWorktrees(ctx, merged, current, true)
}

func eligibleWorktrees(
	ctx context.Context, trees []worktree, current string, eligible func(tree worktree, status string) bool,
) ([]worktree, []string, error) {
	var choices []worktree
	var rows []string
	for _, tree := range trees {
		status := tree.status(ctx)
		if tree.path != current && status != worktreeUnavailable && eligible(tree, status) {
			choices = append(choices, tree)
			rows = append(rows, tree.row(current, status))
		}
	}
	if len(rows) == 0 {
		_, err := fmt.Fprintln(os.Stderr, "No eligible worktrees.")
		return nil, nil, err
	}
	return choices, rows, nil
}

func pickWorktrees(
	ctx context.Context, trees []worktree, current, action string,
	eligible func(tree worktree, status string) bool, options ...string,
) ([]worktree, error) {
	choices, rows, err := eligibleWorktrees(ctx, trees, current, eligible)
	if err != nil || len(rows) == 0 {
		return nil, err
	}
	picked, err := pick(ctx, rows, "worktree "+action, nil, options...)
	if err != nil {
		return nil, err
	}
	selected := make([]worktree, len(picked))
	for i, row := range picked {
		selected[i] = choices[slices.Index(rows, row)]
	}
	return selected, nil
}

func purgeWorktrees(ctx context.Context, trees []worktree, current string) error {
	var targets []worktree
	for _, tree := range trees[1:] {
		if tree.purgeable(ctx, trees, current) {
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
		latest, err := readWorktrees(ctx)
		if err != nil {
			return err
		}
		if !slices.Contains(latest[1:], tree) || !tree.purgeable(ctx, latest, current) {
			return fmt.Errorf("my worktree: worktree changed, refusing to purge %q", tree.path)
		}
		if err := run(ctx, "git", "worktree", "remove", "--force", "--", tree.path); err != nil {
			return err
		}
	}
	return nil
}

func confirmPurge(targets []worktree) error {
	if _, err := fmt.Println("Secondary worktrees to purge:"); err != nil {
		return err
	}
	for _, tree := range targets {
		if _, err := fmt.Printf("- %q\n", tree.path); err != nil {
			return err
		}
	}
	ok, err := confirm("Local changes, untracked files and ignored files will be lost.\nPurge these worktrees? [y/N] ")
	if err != nil {
		return err
	}
	if !ok {
		return errors.New("Cancelled.")
	}
	return nil
}

func (tree worktree) purgeable(ctx context.Context, trees []worktree, current string) bool {
	if tree.locked || tree.unavailable || sameDirectory(tree.path, trees[0].path) ||
		sameDirectory(tree.path, current) || containsWorktree(tree.path, trees) {
		return false
	}
	root, err := quietOutput(ctx, "git", "-C", tree.path, "rev-parse", "--show-toplevel")
	return err == nil && sameDirectory(root, tree.path) && tree.status(ctx) != worktreeUnavailable
}

func removeWorktrees(ctx context.Context, selected []worktree, current string, mergedOnly bool) error {
	var prompt strings.Builder
	for _, tree := range selected {
		prompt.WriteString(tree.row(current, worktreeClean) + "\n")
	}
	ok, err := confirm(prompt.String() + "Remove these worktrees and keep branches? [y/N] ")
	if err != nil || !ok {
		return err
	}
	for _, tree := range selected {
		if err := tree.remove(ctx, mergedOnly); err != nil {
			return err
		}
	}
	return nil
}

func (tree worktree) remove(ctx context.Context, mergedOnly bool) error {
	branch, err := quietOutput(ctx, "git", "-C", tree.path, "symbolic-ref", "HEAD")
	if err != nil || branch != "refs/heads/"+tree.branch {
		return fmt.Errorf("my worktree: branch changed in %q", tree.path)
	}
	if mergedOnly && !tree.merged(ctx, "main-worktree/HEAD") {
		return fmt.Errorf("my worktree: %s is no longer merged", tree.branch)
	}
	head, err := quietOutput(ctx, "git", "-C", tree.path, "rev-parse", "HEAD")
	if err != nil || head != tree.head || tree.status(ctx) != worktreeClean {
		return fmt.Errorf("my worktree: worktree changed, refusing to remove %q", tree.path)
	}
	return run(ctx, "git", "worktree", "remove", "--", tree.path)
}
