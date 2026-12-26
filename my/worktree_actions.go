package main

import (
	"bufio"
	"fmt"
	"os"
	"os/exec"
	"strings"

	"github.com/spf13/cobra"
)

func worktreeAction(name, short string) *cobra.Command {
	return &cobra.Command{
		Use: name, Short: short, Args: cobra.NoArgs,
		RunE: func(_ *cobra.Command, _ []string) error { return manageWorktrees(name) },
	}
}

type worktree struct {
	path, branch, head  string
	locked, unavailable bool
}

func readWorktrees() ([]worktree, error) {
	data, err := output("git", "worktree", "list", "--porcelain", "-z")
	if err != nil {
		return nil, err
	}
	trees := parseWorktrees(data)
	if len(trees) == 0 {
		return nil, fmt.Errorf("my wt: no worktrees found")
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

func (tree worktree) status() string {
	if tree.unavailable {
		return "unavailable"
	}
	changes, err := quietOutput("git", "-C", tree.path, "status", "--porcelain", "--untracked-files=normal", "--ignored", "--ignore-submodules=none")
	switch {
	case err != nil:
		return "unavailable"
	case tree.locked:
		return "locked"
	case changes != "":
		return "dirty"
	default:
		return "clean"
	}
}

func (tree worktree) merged(base string) bool {
	return exec.Command("git", "merge-base", "--is-ancestor", tree.head, base).Run() == nil
}

func manageWorktrees(action string) error {
	current, err := output("git", "rev-parse", "--show-toplevel")
	if err != nil {
		return err
	}
	trees, err := readWorktrees()
	if err != nil {
		return err
	}
	var rows []string
	choices := make(map[string]worktree)
	for i, tree := range trees {
		status := tree.status()
		marker := " "
		if tree.path == current {
			marker = "*"
		}
		branch := tree.branch
		if branch == "" {
			branch = "(detached)"
		}
		row := fmt.Sprintf("%s %s\t%s\t%q", marker, branch, status, tree.path)
		switch action {
		case "list":
			subject, _ := quietOutput("git", "log", "-1", "--format=%h %s", tree.head)
			fmt.Printf("%s\t%s\n", row, subject)
			continue
		case "pick":
			if tree.path == current || status == "unavailable" {
				continue
			}
		default:
			if i == 0 || tree.branch == "" || tree.path == current || status != "clean" {
				continue
			}
			if action == "clean" && !tree.merged(trees[0].head) {
				continue
			}
		}
		rows = append(rows, row)
		choices[row] = tree
	}
	if action == "list" {
		return nil
	}
	if len(rows) == 0 {
		fmt.Fprintln(os.Stderr, "No eligible worktrees.")
		return nil
	}
	mode := "--no-multi"
	if action == "clean" {
		mode = "--multi"
	}
	selected, err := pick(rows, "wt "+action, nil, mode)
	if err != nil {
		return err
	}
	if action == "pick" {
		return shellAction("cd", choices[selected[0]].path)
	}
	for _, row := range selected {
		fmt.Fprintln(os.Stderr, row)
	}
	fmt.Fprint(os.Stderr, "Remove selected worktrees and keep branches? [y/N] ")
	answer, err := bufio.NewReader(os.Stdin).ReadString('\n')
	if err != nil || !strings.EqualFold(strings.TrimSpace(answer), "y") {
		return nil
	}
	for _, row := range selected {
		tree := choices[row]
		branch, err := quietOutput("git", "-C", tree.path, "symbolic-ref", "HEAD")
		if err != nil || branch != "refs/heads/"+tree.branch {
			return fmt.Errorf("my wt: branch changed in %q", tree.path)
		}
		if action == "clean" && !tree.merged("main-worktree/HEAD") {
			return fmt.Errorf("my wt: %s is no longer merged", tree.branch)
		}
		head, err := quietOutput("git", "-C", tree.path, "rev-parse", "HEAD")
		if err != nil || head != tree.head || tree.status() != "clean" {
			return fmt.Errorf("my wt: worktree changed, refusing to remove %q", tree.path)
		}
		if err := run("git", "worktree", "remove", "--", tree.path); err != nil {
			return err
		}
	}
	return nil
}
