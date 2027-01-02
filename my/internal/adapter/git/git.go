package git

import (
	"context"
	"os/exec"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
	"github.com/her0e1c1/dotfiles/my/internal/core/lines"
	"golang.org/x/sync/errgroup"
)

const showTopLevel = "--show-toplevel"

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

func HasRef(ctx context.Context, ref string) bool {
	return exec.CommandContext(ctx, "git", "show-ref", "--verify", "--quiet", ref).Run() == nil
}
