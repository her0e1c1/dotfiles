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
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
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
Purge also discards local changes and detached worktrees. All three keep branches.`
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
	purge := action(cli.PurgeAction,
		"Force-remove secondary worktrees after confirmation, keeping branches", purgeWorktrees)
	purge.Long = `List secondary worktrees and ask once before removing them, keeping their branches.
This discards local changes, untracked and ignored files, even in detached worktrees.
Skip the main and current worktrees, locked or unavailable worktrees, and
worktrees that contain another worktree.`
	command.AddCommand(
		c.goCommand("go"),
		action("list", "Show branches, status, paths and latest commits (* marks current)", listWorktrees),
		remove,
		cleanCommand(),
		purge,
	)
	return shell.WithDirectoryOutput(command, "go")
}

type goOptions struct {
	suffix, copyConfig, pr, mine, requested bool
}

func (c commands) goCommand(name string) *cobra.Command {
	var opts goOptions
	cmd := &cobra.Command{
		Use:   name + " [flags] [--] [name]",
		Short: "Pick a worktree, enter or create one by branch name, or review a PR",
		Long: `Pick another worktree in fzf or enter the worktree for a branch by name.
If needed, create .worktrees/<name> from the local branch, origin/<name> or HEAD.
Add .worktrees/ to .git/info/exclude unless Git already ignores it.

Use --pr [number] to review a GitHub PR in .worktrees/pr-<number> with detached HEAD.
Omit the number to pick an open PR. Reopening a review keeps its files without fetching.
Use -c only for trusted PRs. It copies settings on creation only.`,
		Example: `  my w
  my w feat/login
  my w go clean
  my w go --pr 123
  my w go --pr -r`,
		Args: opts.validate,
		RunE: func(cmd *cobra.Command, args []string) error {
			ctx := cmd.Context()
			if opts.pr {
				return c.review(ctx, args, opts.mine, opts.requested, opts.copyConfig)
			}
			if len(args) == 0 {
				return onWorktrees(ctx, c.enterOtherWorktree)
			}
			return c.enterWorktree(ctx, args[0], opts.suffix, opts.copyConfig)
		},
	}
	cmd.Flags().BoolVarP(&opts.suffix, "suffix", "s", false, "Append three random characters to the name")
	cmd.Flags().BoolVarP(&opts.copyConfig, "copy-config", "c", false, "Copy .env and mise.local.toml on creation")
	cmd.Flags().BoolVar(&opts.pr, "pr", false, "Review a pull request by number or pick one in fzf")
	cmd.Flags().BoolVarP(&opts.mine, "mine", "m", false, "List only PRs you authored with --pr")
	cmd.Flags().BoolVarP(&opts.requested, "review-requested", "r", false, "List only PRs awaiting your review with --pr")
	cmd.MarkFlagsMutuallyExclusive("mine", "review-requested")
	cmd.MarkFlagsMutuallyExclusive("suffix", "pr")
	return cmd
}

func (opts *goOptions) validate(cmd *cobra.Command, args []string) error {
	filter := opts.mine || opts.requested
	if !opts.pr && filter {
		return errors.New("--mine and --review-requested require --pr")
	}
	if len(args) != 0 && filter {
		return errors.New("omit the PR number when using --mine or --review-requested")
	}
	if !opts.pr && len(args) == 0 && (opts.suffix || opts.copyConfig) {
		return errors.New("--suffix and --copy-config need a worktree name")
	}
	return cobra.MaximumNArgs(1)(cmd, args)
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

func (c commands) enterWorktree(ctx context.Context, name string, suffix, copyConfig bool) error {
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
	return c.sh.ChangeDirectory(ctx, dir)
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

func makeIgnoredParent(ctx context.Context, dir string) error {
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
	if err := makeIgnoredParent(ctx, dir); err != nil {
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
	if err := copyWorktreeConfig(copyFrom, dir); err != nil {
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
