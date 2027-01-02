package git

import (
	"context"
	"errors"
	"fmt"
	"os/exec"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

func ValidateBranch(ctx context.Context, name string) error {
	branchName, err := process.QuietOutput(ctx, "git", "check-ref-format", "--branch", name)
	if err != nil || branchName != name {
		return fmt.Errorf("my worktree: invalid branch name %q", name)
	}
	return nil
}

func AddWorktree(ctx context.Context, b Branch, dir string) (bool, error) {
	if HasRef(ctx, b.LocalRef()) {
		return false, process.Run(ctx, "git", "worktree", "add", "--quiet", dir, b.Name)
	}
	if b.Remote == "" {
		b.Remote = "origin"
		if !HasRef(ctx, b.Ref()) {
			return true, process.Run(ctx, "git", "worktree", "add", "--quiet", "-b", b.Name, dir, "HEAD")
		}
	}
	return false, process.Run(ctx, "git", "worktree", "add", "--quiet", "--track", "-b", b.Name, dir, b.Ref())
}

func HeadName(ctx context.Context) (string, error) {
	return process.Output(ctx, "git", "rev-parse", "--abbrev-ref", "HEAD")
}

func SetBranchBase(ctx context.Context, name, base string) error {
	return process.Run(ctx, "git", "config", "branch."+name+".base", base)
}

func Upstream(ctx context.Context, b Branch) (string, error) {
	return process.Output(ctx, "git", "for-each-ref", "--format=%(upstream)", b.LocalRef())
}

func IsAncestor(ctx context.Context, head, base string) bool {
	return exec.CommandContext(ctx, "git", "merge-base", "--is-ancestor", head, base).Run() == nil
}

func ExcludePath(ctx context.Context, parent string) (string, error) {
	_, err := process.QuietOutput(ctx, "git", "-C", parent, "check-ignore", "--quiet", ".")
	if exit, ok := errors.AsType[*exec.ExitError](err); !ok || exit.ExitCode() != 1 {
		return "", nil
	}
	return process.Output(ctx, "git", "-C", parent,
		"rev-parse", "--path-format=absolute", "--git-path", "info/exclude")
}

func WorktreeChanges(ctx context.Context, path string) (string, error) {
	return process.QuietOutput(ctx, "git", "-c", "core.quotePath=false", "-C", path,
		"status", "--porcelain", "--untracked-files=normal", "--ignored", "--ignore-submodules=none")
}

func LocalBranchDetails(ctx context.Context) (string, error) {
	const format = "%(refname:lstrip=2)%09%(committerdate:short)%09%(upstream:short)%09" +
		"%(upstream:track)%09%(objectname:short) %(subject)"
	return process.Output(ctx, "git", "for-each-ref", "--sort=-committerdate", "--format="+format, "refs/heads")
}

func CommitDetails(ctx context.Context, head string) (string, error) {
	return process.QuietOutput(ctx, "git", "log", "-1", "--format=%cs%x09%h %s", head)
}
