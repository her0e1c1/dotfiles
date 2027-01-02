package worktree

import (
	"context"
	"crypto/rand"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"os/exec"
	"path/filepath"
	"slices"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/github"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
	"golang.org/x/sys/unix"
)

type commands struct {
	pick picker.Picker
	sh   shell.Shell
}

func Command(pick picker.Picker, sh shell.Shell) *cobra.Command {
	c := commands{pick: pick, sh: sh}
	command := c.goCommand("worktree")
	command.Aliases = []string{"w", "wt"}
	command.Long += `

Without an action, run go. Use go <name> or -- <name> for a branch named like an action.
Rm and clean skip the main, current, detached, locked and unavailable worktrees,
those containing another worktree and those with changes or untracked files.
Ignored files are listed before confirmation and deleted with the worktree.
Purge also discards local changes and detached worktrees. Only purge --branches and purge --remote delete branches.`
	remove := &cobra.Command{
		Use:   "rm [name]",
		Short: "Confirm and remove unchanged worktrees" + picker.MultiSelectHelp,
		Args:  cobra.MaximumNArgs(1),
		RunE: func(cmd *cobra.Command, args []string) error {
			if len(args) == 0 {
				return onWorktrees(cmd.Context(), c.removePickedWorktrees)
			}
			return onWorktrees(cmd.Context(), removeNamedWorktree(args[0]))
		},
	}
	remove.Long = `Give an exact branch name or use Tab to select multiple unchanged worktrees in fzf.
Enter asks for confirmation before removing them. Their branches stay intact.
Ignored files such as .env do not protect a worktree. The confirmation lists them,
and they are deleted with the worktree.`
	command.AddCommand(
		&cobra.Command{
			Use:   "default",
			Short: "Enter or create the worktree for origin's default branch",
			Args:  cobra.NoArgs,
			RunE: func(cmd *cobra.Command, _ []string) error {
				name, err := defaultBranch(cmd.Context())
				if err != nil {
					return err
				}
				return EnterBranch(cmd.Context(), sh, name)
			},
		},
		c.goCommand("go"),
		action("list", "Show worktrees and local branches with upstream and commit (* marks current)", listWorktrees),
		remove,
		cleanCommand(),
		purgeCommand(),
	)
	return shell.WithDirectoryOutput(command, "go", "default")
}

func (c commands) goCommand(name string) *cobra.Command {
	var suffix, copyConfig bool
	cmd := &cobra.Command{
		Use:   name + " [flags] [--] [name]",
		Short: "Pick a worktree or branch, or enter or create a worktree by name",
		Long: `Pick another worktree or local branch in fzf or enter the worktree for a branch by name.
If needed, create .worktrees/<name> from the local branch, origin/<name> or HEAD.
Add .worktrees/ to .git/info/exclude unless Git already ignores it.
In fzf, Ctrl-V previews recent commits and changes. Ctrl-Y copies the path,
or the name of a branch without a worktree, and exits.`,
		Example: `  my worktree
  my worktree feat/login
  my worktree go clean`,
		Args: func(cmd *cobra.Command, args []string) error {
			if len(args) == 0 && (suffix || copyConfig) {
				return errors.New("--suffix and --copy-config need a worktree name")
			}
			return cobra.MaximumNArgs(1)(cmd, args)
		},
		ValidArgsFunction: func(cmd *cobra.Command, args []string, prefix string) ([]string, cobra.ShellCompDirective) {
			if len(args) != 0 {
				return nil, cobra.ShellCompDirectiveNoFileComp
			}
			names, err := branchChoices(cmd.Context(), prefix)
			if err != nil {
				return nil, cobra.ShellCompDirectiveError
			}
			return names, cobra.ShellCompDirectiveNoFileComp
		},
		RunE: func(cmd *cobra.Command, args []string) error {
			ctx := cmd.Context()
			if len(args) == 0 {
				return onWorktrees(ctx, c.enterOtherWorktree)
			}
			return enterWorktree(ctx, c.sh, args[0], suffix, copyConfig)
		},
	}
	cmd.Flags().BoolVarP(&suffix, "suffix", "s", false, "Append three random characters to the name")
	cmd.Flags().BoolVarP(&copyConfig, "copy-config", "c", false, "Copy .env and mise.local.toml on creation")
	return cmd
}

func cleanCommand() *cobra.Command {
	clean := action("clean",
		"Remove every unchanged worktree already merged after a confirmation, keeping branches", cleanWorktrees)
	clean.Long = `Find unchanged worktrees whose work is merged and ask once before removing them.
Their branches stay intact. A worktree counts as merged when the main worktree HEAD
contains its latest commit, or when its branch name and latest commit match a merged
GitHub pull request, which covers squash merges. A commit added after the merge keeps
the worktree. Clean uses gh to read the ` + strconv.Itoa(github.PullRequestLimit) + ` most recent merged pull requests.
If gh fails, it warns and checks only the main worktree HEAD.
Ignored files such as .env do not protect a worktree. The confirmation lists them,
and they are deleted with the worktree.`
	return clean
}

func EnterBranch(ctx context.Context, sh shell.Shell, name string) error {
	return enterWorktree(ctx, sh, name, false, false)
}

func enterWorktree(ctx context.Context, sh shell.Shell, name string, suffix, copyConfig bool) error {
	root, err := git.Root(ctx)
	if err != nil {
		return err
	}
	trees, err := git.ReadWorktrees(ctx)
	if err != nil {
		return err
	}
	if !copyConfig {
		root = ""
	}
	dir, err := checkoutPath(ctx, git.Branch{Name: name, Remote: ""}, trees, root, suffix)
	if err != nil {
		return err
	}
	return sh.ChangeDirectory(ctx, dir)
}

func validateBranch(ctx context.Context, name string) error {
	branchName, err := process.QuietOutput(ctx, "git", "check-ref-format", "--branch", name)
	if err != nil || branchName != name {
		return fmt.Errorf("my worktree: invalid branch name %q", name)
	}
	return nil
}

func PathForBranch(dir, name string) (string, error) {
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

func MakeIgnoredParent(ctx context.Context, dir string) error {
	parent := filepath.Dir(dir)
	if err := os.MkdirAll(parent, 0o700); err != nil {
		return err
	}
	_, err := process.QuietOutput(ctx, "git", "-C", parent, "check-ignore", "--quiet", ".")
	if exit, ok := errors.AsType[*exec.ExitError](err); !ok || exit.ExitCode() != 1 {
		return nil
	}
	target, err := process.Output(ctx, "git", "-C", parent,
		"rev-parse", "--path-format=absolute", "--git-path", "info/exclude")
	if err != nil {
		return err
	}
	if mkdirErr := os.MkdirAll(filepath.Dir(target), 0o700); mkdirErr != nil {
		return mkdirErr
	}
	file, err := os.OpenFile(target, os.O_APPEND|os.O_CREATE|os.O_WRONLY, 0o600)
	if err != nil {
		return err
	}
	_, err = file.WriteString("\n/.worktrees/\n")
	return errors.Join(err, file.Close())
}

func createWorktree(ctx context.Context, b git.Branch, dir, copyFrom string, suffix bool) (string, error) {
	base, baseErr := process.Output(ctx, "git", "rev-parse", "--abbrev-ref", "HEAD")
	if baseErr != nil {
		return "", baseErr
	}
	if err := MakeIgnoredParent(ctx, dir); err != nil {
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

	newFromHead, err := addWorktree(ctx, b, dir)
	if err != nil {
		if suffix {
			removeReservedDir(dir)
		}
		return "", err
	}
	if newFromHead && base != "HEAD" {
		baseErr = process.Run(ctx, "git", "config", "branch."+b.Name+".base", base)
	}
	if err := CopyConfig(copyFrom, dir); err != nil {
		return "", err
	}
	return dir, baseErr
}

func addWorktree(ctx context.Context, b git.Branch, dir string) (bool, error) {
	if git.HasRef(ctx, b.LocalRef()) {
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

func CopyConfig(from, to string) error {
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

func branchChoices(ctx context.Context, prefix string) ([]string, error) {
	names, err := git.OtherLocalBranches(ctx)
	return slices.DeleteFunc(names, func(name string) bool { return !strings.HasPrefix(name, prefix) }), err
}

func defaultBranch(ctx context.Context) (string, error) {
	name, err := git.QuietOriginDefaultBranchAt(ctx, ".")
	if err != nil || name == "" || !git.HasOriginBranch(ctx, name) {
		return "", errors.New("cannot determine origin's default branch. " +
			"Run 'git remote set-head origin --auto' to set origin/HEAD")
	}
	return name, nil
}
