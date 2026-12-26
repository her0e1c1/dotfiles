package main

import (
	"crypto/rand"
	"errors"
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
		Short:   "Enter the worktree .worktrees/<name>, creating it and its branch if needed (wt)",
		Args:    cobra.ExactArgs(1),
		RunE: func(_ *cobra.Command, args []string) error {
			return enterWorktree(args[0], suffix, copyConfig)
		},
	}
	command.Flags().BoolVarP(&suffix, "suffix", "s", false, "Append three random characters to the name")
	command.Flags().BoolVarP(&copyConfig, "copy-config", "c", false, "Copy .env and mise.local.toml into the worktree")
	return command
}

func enterWorktree(name string, suffix, copyConfig bool) error {
	root, err := output("git", "rev-parse", "--show-toplevel")
	if err != nil {
		return err
	}
	base, err := output("git", "rev-parse", "--abbrev-ref", "HEAD")
	if err != nil {
		return err
	}
	// The first entry is the main worktree. Nest under it so that removing one linked worktree
	// never deletes another.
	trees, err := output("git", "worktree", "list", "--porcelain", "-z")
	if err != nil {
		return err
	}
	first, _, _ := strings.Cut(trees, "\x00")
	parent := strings.TrimPrefix(first, "worktree ") + "/.worktrees"
	dir := parent + "/" + name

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
		_ = unix.Rmdir(dir)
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
		// The worktree exists, so enter it even if Git cannot write the setting.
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
