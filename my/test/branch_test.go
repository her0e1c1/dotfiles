package cli_test

import (
	"os"
	"os/exec"
	"strings"
	"testing"
)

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

func TestBranchList(t *testing.T) {
	dir := setupCLI(t) + "/project"
	t.Setenv("LC_ALL", "C")
	t.Setenv("GIT_COMMITTER_DATE", "2024-01-01T00:00:00Z")
	newGitRepo(t, dir, "trunk")
	t.Chdir(dir)
	originRef(t, "trunk")
	gitRun(t, "branch", "alpha")
	gitRun(t, "branch", "--set-upstream-to=origin/trunk")
	t.Setenv("GIT_COMMITTER_DATE", "2024-01-02T00:00:00Z")
	gitRun(t, "commit", "-qm", "second", "--allow-empty")
	for _, name := range []string{"branch", "b", "br"} {
		got := runCLI(t, 0, "", name, "list").out
		checkEqual(t, got, "* trunk\t2024-01-02\torigin/trunk [ahead 1]\t"+dir+"\n  alpha\t2024-01-01\t \t\n")
	}
}

func TestBranchSwitch(t *testing.T) {
	home := setupCLI(t)
	newGitRepo(t, "main", "trunk")
	t.Chdir("main")
	originRef(t, "trunk")
	gitRun(t, "worktree", "add", "-qb", "feat/linked", "../side tree")
	gitRun(t, "branch", "topic")
	gitRun(t, "branch", "list")
	gitRun(t, "update-ref", "refs/remotes/origin/remote-only", "HEAD")
	runCLI(t, 2, "", "branch", "switch", "topic")
	runCLI(t, 2, "", "b", "topic", "extra")
	for _, missing := range []string{"feat", "top", "delete", "remote-only"} {
		checkContains(t, runCLI(t, 1, "", "br", "cd", missing).err, "no local branch named", missing)
	}
	checkEqual(t, gitRun(t, "branch", "--show-current"), "trunk")
	runCmd(t, 1, "", "git", "show-ref", "--verify", "--quiet", "refs/heads/remote-only")
	runCLI(t, 0, "", "branch", "cd", "topic")
	checkEqual(t, gitRun(t, "branch", "--show-current"), "topic")
	runCLI(t, 0, "", "b", "--", "list")
	checkEqual(t, gitRun(t, "branch", "--show-current"), "list")
	runCLI(t, 0, "", "br", "trunk")
	got := runCmd(t, 0, "", "bash", "-ec", `eval "$(my init bash)"; my b feat/linked; pwd -P; my b default; pwd -P`)
	checkEqual(t, got.out, home+"/side tree\n"+home+"/main\n")
	checkEqual(t, gitRun(t, "-C", "../side tree", "branch", "--show-current"), "feat/linked")
	checkEqual(t, gitRun(t, "branch", "--show-current"), "trunk")
}

func TestBranchPicker(t *testing.T) {
	home := setupCLI(t)
	newGitRepo(t, ".", "main")
	gitRun(t, "branch", "unused")
	stubPicker(t)
	for _, args := range [][]string{{"branch"}, {"b", "cd"}} {
		runCLI(t, 130, "", args...)
		checkEqual(t, readFile(t, "candidates"), "unused")
		checkEqual(t, gitRun(t, "branch", "--show-current"), "main")
		writeFile(t, home+"/selection", "unused\x00")
		runCLI(t, 0, "", args...)
		checkEqual(t, gitRun(t, "branch", "--show-current"), "unused")
		if err := os.Remove("selection"); err != nil {
			t.Fatal(err)
		}
		gitRun(t, "switch", "-q", "main")
	}
}

func TestBranchDefault(t *testing.T) {
	setupCLI(t)
	newGitRepo(t, ".", "trunk")
	gitRun(t, "switch", "-qc", "main")
	runCLI(t, 1, "", "b", "default")
	checkEqual(t, gitRun(t, "branch", "--show-current"), "main")
	originRef(t, "trunk")
	runCLI(t, 0, "", "b", "default")
	checkEqual(t, gitRun(t, "branch", "--show-current"), "trunk")
	gitRun(t, "switch", "-q", "main")
	gitRun(t, "branch", "-d", "trunk")
	runCLI(t, 1, "", "b", "default")
	checkEqual(t, gitRun(t, "branch", "--show-current"), "main")
	if strings.Contains(gitRun(t, "branch"), "trunk") {
		t.Fatal("recreated the missing branch")
	}
}
