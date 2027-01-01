package git

import (
	"context"
	"fmt"
	"os/exec"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/lines"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"golang.org/x/sync/errgroup"
)

const (
	PullRequestLimit = 1000
	showTopLevel     = "--show-toplevel"
)

func ReadInOrder[T, R any](ctx context.Context, items []T, read func(T) (R, error)) ([]R, error) {
	const maxConcurrentGitReads = 8
	results := make([]R, len(items))
	var group errgroup.Group
	group.SetLimit(maxConcurrentGitReads)
	for i, item := range items {
		if ctx.Err() != nil {
			break
		}
		group.Go(func() error {
			result, err := read(item)
			results[i] = result
			return err
		})
	}
	if err := group.Wait(); err != nil {
		return nil, err
	}
	return results, ctx.Err()
}

type Checkout struct {
	Root, CommonDir string
	Linked          bool
}

func revParseOutput(cmd *exec.Cmd) (string, error) {
	out, err := cmd.Output()
	return strings.TrimSuffix(string(out), "\n"), err
}

func revParse(ctx context.Context, dir string, flags ...string) (string, error) {
	args := []string{"-C", dir, "rev-parse", "--path-format=absolute"}
	return revParseOutput(process.QuietCommand(ctx, "git", slices.Concat(args, flags)...))
}

func Root(ctx context.Context) (string, error) {
	return revParseOutput(process.Command(ctx, "git", "rev-parse", showTopLevel))
}

func QuietRootAt(ctx context.Context, dir string) (string, error) {
	return revParse(ctx, dir, showTopLevel)
}

func CheckoutAt(ctx context.Context, dir string) Checkout {
	flags := []string{"--git-dir", "--git-common-dir", showTopLevel}
	out, err := revParse(ctx, dir, flags...)
	if err != nil {
		return Checkout{}
	}
	paths := strings.Split(out, "\n")
	if len(paths) != len(flags) {
		paths = make([]string, len(flags))
		for i, flag := range flags {
			paths[i], err = revParse(ctx, dir, flag)
			if err != nil {
				return Checkout{}
			}
		}
	}
	return Checkout{Root: paths[2], CommonDir: paths[1], Linked: paths[0] != paths[1]}
}

func ReadCheckouts(ctx context.Context, paths []string) ([]Checkout, error) {
	return ReadInOrder(ctx, paths, func(path string) (Checkout, error) {
		return CheckoutAt(ctx, path), nil
	})
}

func MainRepositoryRoots(ctx context.Context, directories []string) ([]string, error) {
	checkouts, err := ReadCheckouts(ctx, directories)
	if err != nil {
		return nil, err
	}
	var roots []string
	for _, tree := range checkouts {
		if !tree.Linked {
			roots = append(roots, tree.Root)
		}
	}
	return lines.Unique(roots), nil
}

func SwitchBranch(ctx context.Context, sh shell.Session, name string) error {
	row, err := process.Output(ctx, "git", "for-each-ref",
		"--format=%(HEAD)%(refname:lstrip=2)%09%(worktreepath)", "refs/heads/"+name)
	if err != nil {
		return err
	}
	branch, path, _ := strings.Cut(row, "\t")
	if branch == "*"+name {
		return nil
	}
	if branch != " "+name {
		return fmt.Errorf("no local branch named %q", name)
	}
	if path != "" {
		return sh.ChangeDirectory(ctx, path)
	}
	return process.Run(ctx, "git", "switch", "--no-guess", "--", name)
}

func HasRef(ctx context.Context, ref string) bool {
	return exec.CommandContext(ctx, "git", "show-ref", "--verify", "--quiet", ref).Run() == nil
}
