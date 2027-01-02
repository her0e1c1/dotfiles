package cli_test

import (
	"strings"
	"testing"
)

func TestWorktreeBranchList(t *testing.T) {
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
	got := squeeze(wt(t, "list"))
	checkContains(t, got, "BRANCH STATUS PATH DATE UPSTREAM COMMIT",
		"* trunk clean "+dir+" 2024-01-02 origin/trunk [ahead 1]", "alpha branch 2024-01-01")
	if strings.Contains(got, "trunk branch") {
		t.Fatal(got)
	}
}

func TestWorktreeBranchPicker(t *testing.T) {
	home := setupCLI(t)
	newGitRepo(t, ".", "main")
	gitRun(t, "branch", "unused")
	stubNavigation(t)
	runCLI(t, 130, "", "w")
	row := readFile(t, "candidates")
	id, shown, _ := strings.Cut(row, "\t")
	checkEqual(t, id, "unused")
	checkEqual(t, squeeze(shown), "unused branch")
	checkContains(t, readFile(t, "args"), "Enter: go   Ctrl-V: preview   Ctrl-Y: copy path or branch\n")
	writeFile(t, "selection", "ctrl-y\x00"+row+"\x00")
	runCLI(t, 0, "", "w")
	checkEqual(t, readFile(t, "clipboard"), "unused")
	checkAbsent(t, ".worktrees/unused")
	writeFile(t, "selection", "\x00"+row+"\x00")
	checkEqual(t, wt(t, "go"), home+"/.worktrees/unused")
	checkEqual(t, gitRun(t, "branch", "--show-current"), "main")
	checkEqual(t, gitRun(t, "-C", ".worktrees/unused", "branch", "--show-current"), "unused")
}

func TestRemovedBranchCommands(t *testing.T) {
	setupCLI(t)
	for _, name := range []string{"branch", "br", "b"} {
		runCLI(t, 2, "", name)
	}
}

func TestWorktreeDefault(t *testing.T) {
	home := setupCLI(t)
	newGitRepo(t, ".", "trunk")
	gitRun(t, "switch", "-qc", "main")
	runCLI(t, 1, "", "w", "default")
	originRef(t, "trunk")
	gitRun(t, "branch", "-d", "trunk")
	checkEqual(t, wt(t, "default"), home+"/.worktrees/trunk")
	checkEqual(t, bashInitRun(t, 0, `my w default; pwd -P`), home+"/.worktrees/trunk\n")
	checkEqual(t, gitRun(t, "branch", "--show-current"), "main")
}
