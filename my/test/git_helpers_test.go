package cli_test

import (
	"os/exec"
	"strings"
	"testing"
)

func gitRun(t *testing.T, args ...string) string {
	t.Helper()
	return strings.TrimSpace(runCmd(t, 0, "", "git", args...).out)
}

func newGitRepo(t *testing.T, path, branch string) {
	t.Helper()
	gitRun(t, "init", "-qb", branch, path)
	gitRun(t, "-C", path, "commit", "-qm", "first", "--allow-empty")
}

func originRef(t *testing.T, branch string) {
	t.Helper()
	gitRun(t, "remote", "add", "origin", "../offline")
	gitRun(t, "update-ref", "refs/remotes/origin/"+branch, "HEAD")
	gitRun(t, "remote", "set-head", "origin", branch)
}

func wrapGit(t *testing.T, body string) {
	t.Helper()
	path, err := exec.LookPath("git")
	if err != nil {
		t.Fatal(err)
	}
	t.Setenv("REAL_GIT", path)
	stub(t, "git", body)
}

func redirectWorktree(t *testing.T, tree string) {
	t.Helper()
	gitRun(t, "-C", tree, "config", "extensions.worktreeConfig", "true")
	gitRun(t, "-C", tree, "config", "--worktree", "core.worktree", t.TempDir())
}
