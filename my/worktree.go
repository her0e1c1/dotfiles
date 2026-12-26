package main

import (
	"crypto/rand"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"os/exec"
	"path/filepath"
	"strings"

	"github.com/spf13/cobra"
	"golang.org/x/sys/unix"
)

func worktreeCommand() *cobra.Command {
	var suffix, copyConfig bool
	command := &cobra.Command{
		Use:     "worktree [flags] [--] <name>",
		Aliases: []string{"wt"},
		Short:   "Create, enter and manage worktrees (wt)",
		Long:    "Enter .worktrees/<name>, creating it and its branch as needed. Use -- before names such as list. Removal skips the main, current, detached and locked worktrees and any with changes, untracked or ignored files.",
		Args:    cobra.ExactArgs(1),
		RunE: func(_ *cobra.Command, args []string) error {
			return enterWorktree(args[0], suffix, copyConfig)
		},
	}
	command.Flags().BoolVarP(&suffix, "suffix", "s", false, "Append three random characters to the name")
	command.Flags().BoolVarP(&copyConfig, "copy-config", "c", false, "Copy .env and mise.local.toml into the worktree")
	command.AddCommand(
		worktreeAction("list", "Show branches, status, paths and latest commits (* marks current)"),
		worktreeAction("pick", "Choose another worktree in fzf and enter it"),
		worktreeAction("remove", "Choose a clean worktree in fzf and confirm removal, keeping its branch"),
		worktreeAction("clean", "Select clean branches merged into the main worktree HEAD with Tab and confirm worktree removal"),
	)
	return command
}

func enterWorktree(name string, suffix, copyConfig bool) error {
	branchName, err := quietOutput("git", "check-ref-format", "--branch", name)
	if err != nil || branchName != name {
		return fmt.Errorf("my wt: invalid branch name %q", name)
	}
	root, err := output("git", "rev-parse", "--show-toplevel")
	if err != nil {
		return err
	}
	base, err := output("git", "rev-parse", "--abbrev-ref", "HEAD")
	if err != nil {
		return err
	}
	trees, err := readWorktrees()
	if err != nil {
		return err
	}
	dir := trees[0].path
	parent := filepath.Join(dir, ".worktrees")
	for _, part := range strings.Split(".worktrees/"+name, "/") {
		dir = filepath.Join(dir, part)
		info, err := os.Lstat(dir)
		if errors.Is(err, fs.ErrNotExist) {
			continue
		}
		if err != nil {
			return err
		}
		if info.Mode()&os.ModeSymlink != 0 {
			return fmt.Errorf("my wt: refusing to follow symlink %s", dir)
		}
	}

	if _, err := os.Stat(dir + "/.git"); err == nil && !suffix {
		return shellAction("cd", dir)
	}
	if err := os.MkdirAll(filepath.Dir(dir), 0o777); err != nil {
		return err
	}
	if suffix {
		if dir, err = makeSuffixedDir(dir); err != nil {
			return err
		}
	}
	branch := strings.TrimPrefix(dir, parent+"/")

	newFromHead := false
	switch {
	case hasRef("refs/heads/" + branch):
		err = run("git", "worktree", "add", dir, branch)
	case hasRef("refs/remotes/origin/" + branch):
		err = run("git", "worktree", "add", "--track", "-b", branch, dir, "refs/remotes/origin/"+branch)
	default:
		newFromHead = true
		err = run("git", "worktree", "add", "-b", branch, dir, "HEAD")
	}
	if err != nil {
		if suffix {
			_ = unix.Rmdir(dir)
		}
		return err
	}

	if copyConfig {
		for _, file := range []string{".env", "mise.local.toml"} {
			if err := copyNewFile(root+"/"+file, dir+"/"+file); err != nil {
				return err
			}
		}
	}
	if newFromHead && base != "HEAD" {
		_ = run("git", "config", "branch."+branch+".base", base)
	}
	return shellAction("cd", dir)
}

func hasRef(ref string) bool {
	return exec.Command("git", "show-ref", "--verify", "--quiet", ref).Run() == nil
}

func makeSuffixedDir(prefix string) (string, error) {
	for {
		dir := prefix + "-" + strings.ToLower(rand.Text()[:3])
		if err := os.Mkdir(dir, 0o700); !errors.Is(err, fs.ErrExist) {
			return dir, err
		}
	}
}

func copyNewFile(source, target string) error {
	info, err := os.Stat(source)
	if err != nil || !info.Mode().IsRegular() {
		return nil
	}
	data, err := os.ReadFile(source)
	if err != nil {
		return err
	}
	file, err := os.OpenFile(target, os.O_WRONLY|os.O_CREATE|os.O_EXCL, info.Mode().Perm())
	if errors.Is(err, fs.ErrExist) {
		return nil
	}
	if err != nil {
		return err
	}
	_, err = file.Write(data)
	return errors.Join(err, file.Close())
}
