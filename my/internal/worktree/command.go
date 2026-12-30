package worktree

import (
	"context"
	"crypto/rand"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
	"golang.org/x/sys/unix"
)

func Command() *cobra.Command {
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
	remove := action("rm",
		"Confirm and remove unchanged worktrees"+fzf.MultiSelectHelp, removePickedWorktrees)
	remove.Long = `Use Tab to select multiple unchanged worktrees in fzf.
Enter asks for confirmation before removing them. Their branches stay intact.`
	purge := action(cli.PurgeAction,
		"Force-remove secondary worktrees after confirmation, keeping branches", purgeWorktrees)
	purge.Long = `List secondary worktrees and ask once before removing them, keeping their branches.
This discards local changes, untracked and ignored files, even in detached worktrees.
Skip the main and current worktrees, locked or unavailable worktrees, and
worktrees that contain another worktree.`
	command.AddCommand(
		prCommand(),
		action("list", "Show branches, status, paths and latest commits (* marks current)", listWorktrees),
		action("cd", "Choose another worktree in fzf and enter it", enterOtherWorktree),
		remove,
		action("clean",
			"Remove every unchanged worktree merged into the main worktree HEAD after a confirmation, keeping branches",
			cleanWorktrees),
		purge,
	)
	return command
}

func enterWorktree(ctx context.Context, name string, suffix, copyConfig bool) error {
	if err := validateBranch(ctx, name); err != nil {
		return err
	}
	root, err := process.Output(ctx, "git", "rev-parse", "--show-toplevel")
	if err != nil {
		return err
	}
	trees, err := git.ReadWorktrees(ctx)
	if err != nil {
		return err
	}
	dir, err := pathForBranch(trees[0].Path, name)
	if err != nil {
		return err
	}
	if _, statErr := os.Stat(dir + "/.git"); statErr == nil && !suffix {
		return shell.ChangeDirectory(dir, false)
	}
	if !copyConfig {
		root = ""
	}
	branch := Branch{Name: name, Remote: ""}
	dir, err = branch.createWorktree(ctx, dir, root, suffix)
	if err != nil {
		return err
	}
	return shell.ChangeDirectory(dir, false)
}

func validateBranch(ctx context.Context, name string) error {
	branchName, err := process.QuietOutput(ctx, "git", "check-ref-format", "--branch", name)
	if err != nil || branchName != name {
		return fmt.Errorf("my worktree: invalid branch name %q", name)
	}
	return nil
}

func pathForBranch(dir, name string) (string, error) {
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

func (b Branch) createWorktree(ctx context.Context, dir, copyFrom string, suffix bool) (string, error) {
	base, baseErr := process.Output(ctx, "git", "rev-parse", "--abbrev-ref", "HEAD")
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
		b.Name += extra
	}

	newFromHead, err := b.addWorktree(ctx, dir)
	if err != nil {
		if suffix {
			removeReservedDir(dir)
		}
		return "", err
	}
	if newFromHead && base != "HEAD" {
		baseErr = process.Run(ctx, "git", "config", "branch."+b.Name+".base", base)
	}
	if err := copyWorktreeConfig(copyFrom, dir); err != nil {
		return "", err
	}
	return dir, baseErr
}

func (b Branch) addWorktree(ctx context.Context, dir string) (bool, error) {
	if git.HasRef(ctx, b.localRef()) {
		return false, process.Run(ctx, "git", "worktree", "add", "--quiet", dir, b.Name)
	}
	if b.Remote == "" {
		b.Remote = "origin"
		if !git.HasRef(ctx, b.Ref()) {
			return true, process.Run(ctx, "git", "worktree", "add", "--quiet", "-b", b.Name, dir, "HEAD")
		}
	}
	return false, process.Run(ctx, "git", "worktree", "add", "--quiet", "--track", "-b", b.Name, dir, b.Ref())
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
		process.Report(fmt.Errorf("my worktree: removing %s: %w", dir, err))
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
