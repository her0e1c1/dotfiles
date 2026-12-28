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
	cdAction            = "cd"
	cleanAction         = "clean"
	listAction          = "list"
	worktreeClean       = "clean"
	worktreeUnavailable = "unavailable"
)

func worktreeAction(name, short string) *cobra.Command {
	return &cobra.Command{
		Use: name, Short: short, Args: cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error { return manageWorktrees(cmd.Context(), name) },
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

func (tree worktree) eligible(ctx context.Context, action, current, status string, main worktree) bool {
	if tree.path == current || status == worktreeUnavailable {
		return false
	}
	if action == cdAction {
		return true
	}
	if tree.path == main.path || tree.branch == "" || status != worktreeClean {
		return false
	}
	return action != cleanAction || tree.merged(ctx, main.head)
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

func manageWorktrees(ctx context.Context, action string) error {
	current, err := output(ctx, "git", "rev-parse", "--show-toplevel")
	if err != nil {
		return err
	}
	trees, err := readWorktrees(ctx)
	if err != nil {
		return err
	}
	switch action {
	case listAction:
		return listWorktrees(ctx, trees, current)
	case "purge":
		return purgeWorktrees(ctx, trees, current)
	default:
		return selectWorktrees(ctx, trees, current, action)
	}
}

func selectWorktrees(ctx context.Context, trees []worktree, current, action string) error {
	var rows []string
	choices := make(map[string]worktree)
	for _, tree := range trees {
		status := tree.status(ctx)
		if tree.eligible(ctx, action, current, status, trees[0]) {
			row := tree.row(current, status)
			rows = append(rows, row)
			choices[row] = tree
		}
	}
	if len(rows) == 0 {
		_, err := fmt.Fprintln(os.Stderr, "No eligible worktrees.")
		return err
	}
	mode := "--no-multi"
	if action == cleanAction {
		mode = "--multi"
	}
	selected, err := pick(ctx, rows, "worktree "+action, nil, mode)
	if err != nil {
		return err
	}
	if action == cdAction {
		return changeDirectory(choices[selected[0]].path, false)
	}
	return removeWorktrees(ctx, selected, choices, action == cleanAction)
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

func removeWorktrees(ctx context.Context, selected []string, choices map[string]worktree, mergedOnly bool) error {
	ok, err := confirm(strings.Join(selected, "\n") + "\nRemove selected worktrees and keep branches? [y/N] ")
	if err != nil || !ok {
		return err
	}
	for _, row := range selected {
		if err := choices[row].remove(ctx, mergedOnly); err != nil {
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
