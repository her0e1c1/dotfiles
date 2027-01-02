package git_test

import (
	"context"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"slices"
	"testing"
	"testing/synctest"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
)

func TestReadGitInOrderLimitsConcurrentReads(t *testing.T) {
	synctest.Test(t, func(t *testing.T) {
		start := time.Now()
		delays := []time.Duration{8, 7, 6, 5, 4, 3, 2, 1, 1}
		got, err := git.ReadInOrder(t.Context(), delays, func(delay time.Duration) (time.Duration, error) {
			time.Sleep(delay)
			return time.Since(start), nil
		})
		if err != nil {
			t.Fatal(err)
		}
		want := []time.Duration{8, 7, 6, 5, 4, 3, 2, 1, 2}
		if !slices.Equal(got, want) {
			t.Errorf("completion times in input order = %v, want %v", got, want)
		}
	})
}

func TestMainRepositoryRootsCanceled(t *testing.T) {
	ctx, cancel := context.WithCancel(t.Context())
	cancel()
	if _, err := git.MainRepositoryRoots(ctx, []string{"."}); !errors.Is(err, context.Canceled) {
		t.Errorf("mainRepositoryRoots() returned %v, want context.Canceled", err)
	}
}

func TestMainRepositoryRootsKeepVisitOrder(t *testing.T) {
	for _, name := range []string{"GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE"} {
		t.Setenv(name, "")
		if err := os.Unsetenv(name); err != nil {
			t.Fatal(err)
		}
	}
	parent, err := filepath.EvalSymlinks(t.TempDir())
	if err != nil {
		t.Fatal(err)
	}
	t.Setenv("GIT_CEILING_DIRECTORIES", parent)
	const repositories = 20
	visits := make([]string, 0, 1+4*repositories)
	visits = append(visits, "invalid\x00path")
	want := make([]string, 0, repositories)
	for i := range repositories {
		root := filepath.Join(parent, fmt.Sprint("repository ", i))
		source := filepath.Join(root, "src")
		if err := exec.CommandContext(t.Context(), "git", "init", "-q", root).Run(); err != nil {
			t.Fatal(err)
		}
		if err := os.Mkdir(source, 0o700); err != nil {
			t.Fatal(err)
		}
		visits = append(visits, source, filepath.Join(parent, "gone"), parent, root)
		want = append(want, root)
	}
	if got, err := git.MainRepositoryRoots(t.Context(), visits); err != nil || !slices.Equal(got, want) {
		t.Errorf("mainRepositoryRoots() = %q, %v, want %q", got, err, want)
	}
}
