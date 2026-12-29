package main

import (
	"context"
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
		Use:     "worktree [flags] [--] [name]",
		Aliases: []string{"w", "wt"},
		Short:   "Pick a worktree and enter it, or create and enter one by name",
		Long: "Without a name, pick another worktree in fzf and enter it, like cd. " +
			"With a name, enter .worktrees/<name>, creating it and its branch as needed. " +
			"List prints the worktrees. Use -- before a name equal to an action name. " +
			"Rm removes the worktrees you choose, and clean every one merged into the main worktree HEAD. " +
			"Both skip the main, current, detached and locked worktrees and any with changes, " +
			"untracked or ignored files. Purge also removes unmerged, dirty and detached worktrees. " +
			"All three keep the branches.",
		Example: "  my w\n  my w feat/login\n  my w list\n  my w -- clean",
		Args: func(cmd *cobra.Command, args []string) error {
			if len(args) == 0 && (suffix || copyConfig) {
				return errors.New("--suffix and --copy-config need a worktree name")
			}
			return cobra.MaximumNArgs(1)(cmd, args)
		},
		RunE: func(cmd *cobra.Command, args []string) error {
			if len(args) == 0 {
				return onWorktrees(cmd.Context(), enterOtherWorktree)
			}
			return enterWorktree(cmd.Context(), args[0], suffix, copyConfig)
		},
	}
	command.Flags().BoolVarP(&suffix, "suffix", "s", false, "Append three random characters to the name")
	command.Flags().BoolVarP(&copyConfig, "copy-config", "c", false, "Copy .env and mise.local.toml into the worktree")
	remove := worktreeAction("rm",
		"Confirm and remove unchanged worktrees"+multiSelectHelp, removePickedWorktrees)
	remove.Long = `Use Tab to select multiple unchanged worktrees in fzf.
Enter asks for confirmation before removing them. Their branches stay intact.`
	purge := worktreeAction(purgeAction,
		"Force-remove secondary worktrees after confirmation, keeping branches", purgeWorktrees)
	purge.Long = `List secondary worktrees and ask once before removing them, keeping their branches.
This discards local changes, untracked and ignored files, even in detached worktrees.
Skip the main and current worktrees, locked or unavailable worktrees, and
worktrees that contain another worktree.`
	command.AddCommand(
		worktreePRCommand(),
		worktreeAction("list", "Show branches, status, paths and latest commits (* marks current)", listWorktrees),
		worktreeAction("cd", "Choose another worktree in fzf and enter it", enterOtherWorktree),
		remove,
		worktreeAction("clean",
			"Remove every unchanged worktree merged into the main worktree HEAD after a confirmation, keeping branches",
			cleanWorktrees),
		purge,
	)
	return command
}

func enterWorktree(ctx context.Context, name string, suffix, copyConfig bool) error {
	if err := validateWorktreeBranch(ctx, name); err != nil {
		return err
	}
	root, err := output(ctx, "git", "rev-parse", "--show-toplevel")
	if err != nil {
		return err
	}
	trees, err := readWorktrees(ctx)
	if err != nil {
		return err
	}
	dir, err := worktreePath(trees[0].path, name)
	if err != nil {
		return err
	}
	if _, statErr := os.Stat(dir + "/.git"); statErr == nil && !suffix {
		return changeDirectory(dir, false)
	}
	if !copyConfig {
		root = ""
	}
	dir, err = createWorktree(ctx, dir, name, "", root, suffix)
	if err != nil {
		return err
	}
	return changeDirectory(dir, false)
}

func validateWorktreeBranch(ctx context.Context, name string) error {
	branchName, err := quietOutput(ctx, "git", "check-ref-format", "--branch", name)
	if err != nil || branchName != name {
		return fmt.Errorf("my worktree: invalid branch name %q", name)
	}
	return nil
}

func worktreePath(dir, name string) (string, error) {
	for part := range strings.SplitSeq(".worktrees/"+name, "/") {
		dir = filepath.Join(dir, part)
		info, err := os.Lstat(dir)
		if errors.Is(err, fs.ErrNotExist) {
			continue
		}
		if err != nil {
			return "", err
		}
		if info.Mode()&os.ModeSymlink != 0 {
			return "", fmt.Errorf("my worktree: refusing to follow symlink %s", dir)
		}
	}
	return dir, nil
}

func createWorktree(ctx context.Context, dir, branch, remote, copyFrom string, suffix bool) (string, error) {
	base, baseErr := output(ctx, "git", "rev-parse", "--abbrev-ref", "HEAD")
	if baseErr != nil {
		return "", baseErr
	}
	if err := os.MkdirAll(filepath.Dir(dir), 0o700); err != nil {
		return "", err
	}
	if suffix {
		extra, err := reserveSuffix(dir)
		if err != nil {
			return "", err
		}
		dir += extra
		branch += extra
	}

	newFromHead, err := addWorktree(ctx, dir, branch, remote)
	if err != nil {
		if suffix {
			removeReservedDir(dir)
		}
		return "", err
	}
	if newFromHead && base != "HEAD" {
		baseErr = run(ctx, "git", "config", "branch."+branch+".base", base)
	}
	if err := copyWorktreeConfig(copyFrom, dir); err != nil {
		return "", err
	}
	return dir, baseErr
}

func addWorktree(ctx context.Context, dir, branch, remote string) (bool, error) {
	if hasRef(ctx, "refs/heads/"+branch) {
		return false, run(ctx, "git", "worktree", "add", "--quiet", dir, branch)
	}
	if remote == "" && hasRef(ctx, "refs/remotes/origin/"+branch) {
		remote = "origin"
	}
	if remote != "" {
		return false, run(ctx, "git", "worktree", "add", "--quiet",
			"--track", "-b", branch, dir, "refs/remotes/"+remote+"/"+branch)
	}
	return true, run(ctx, "git", "worktree", "add", "--quiet", "-b", branch, dir, "HEAD")
}

func hasRef(ctx context.Context, ref string) bool {
	return exec.CommandContext(ctx, "git", "show-ref", "--verify", "--quiet", ref).Run() == nil
}

func reserveSuffix(prefix string) (string, error) {
	for {
		suffix := "-" + strings.ToLower(rand.Text()[:3])
		if err := os.Mkdir(prefix+suffix, 0o700); !errors.Is(err, fs.ErrExist) {
			return suffix, err
		}
	}
}

func removeReservedDir(dir string) {
	if err := unix.Rmdir(dir); err != nil && !errors.Is(err, fs.ErrNotExist) {
		report(fmt.Errorf("my worktree: removing %s: %w", dir, err))
	}
}

func copyWorktreeConfig(from, to string) error {
	if from == "" {
		return nil
	}
	for _, file := range []string{".env", "mise.local.toml"} {
		if err := copyNewFile(from+"/"+file, to+"/"+file); err != nil {
			return err
		}
	}
	return nil
}

func copyNewFile(source, target string) error {
	info, err := os.Stat(source)
	if errors.Is(err, fs.ErrNotExist) {
		return nil
	}
	if err != nil {
		return err
	}
	if !info.Mode().IsRegular() {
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
