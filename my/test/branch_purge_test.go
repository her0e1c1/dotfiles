package cli_test

import (
	"strings"
	"testing"
	"time"
)

func gitPast(t *testing.T, args ...string) string {
	t.Helper()
	cmd := append([]string{"GIT_COMMITTER_DATE=2020-01-01T00:00:00Z", "git"}, args...)
	return strings.TrimSpace(runCmd(t, 0, "", "env", cmd...).out)
}

func setupOrigin(t *testing.T) string {
	t.Helper()
	home := setupCLI(t)
	t.Setenv("GH_REPO", "someone/else")
	gitRun(t, "init", "-q", "--bare", "-b", "master", "origin.git")
	gitRun(t, "clone", "-q", "origin.git", "main")
	t.Chdir("main")
	gitPast(t, "commit", "-qm", "first", "--allow-empty")
	gitRun(t, "push", "-q", "origin", "master")
	return home
}

func setupPurge(t *testing.T) string {
	t.Helper()
	home := setupOrigin(t)
	writeFile(t, home+"/open", `[{"headRefName":"open/tagged","baseRefName":"stack-base"}]`)
	stub(t, "gh", `[[ $* == 'pr list --state open '* && -z $GH_REPO ]] || exit 1
cat "$HOME/open"`)
	gitPast(t, "switch", "-qc", "used-by-main")
	gitPast(t, "branch", "old/plain", gitPast(t, "commit-tree", "-p", "HEAD", "-m", "unmerged", "HEAD^{tree}"))
	return home
}

func TestBranchPurge(t *testing.T) {
	home := setupPurge(t)
	for _, branch := range []string{"old/tagged", "stack-base"} {
		gitPast(t, "branch", branch)
	}
	gitRun(t, "tag", "old/tagged")
	gitRun(t, "-c", "core.logAllRefUpdates=false", "branch", "old/no-reflog")
	gitPast(t, "worktree", "add", "-qb", "old/worktree", "../old")
	gitPast(t, "worktree", "add", "-qb", "open/tagged", "../open-tagged")
	gitRun(t, "tag", "open/tagged")
	gitPast(t, "worktree", "add", "-qb", "locked", "../locked")
	gitRun(t, "worktree", "lock", "../locked")
	gitPast(t, "worktree", "add", "-q", "--detach", "../detached")
	gitPast(t, "worktree", "add", "-q", "--detach", "../runner")
	gitRun(t, "worktree", "add", "-qb", "today", "../today")
	gitRun(t, "worktree", "add", "-q", "--detach", "../recent")
	for _, dir := range []string{"old", "detached", "locked", "open-tagged", "today", "recent", "runner/sub"} {
		writeFile(t, home+"/"+dir+"/draft", "draft")
	}
	gitRun(t, "update-ref", "refs/remotes/origin/stale", "HEAD")
	checkWriteFailure(t, "y\n", 1, "wt", "purge", "--branches")
	checkContains(t, runCLI(t, 0, "", "wt", "purge", "--branches").out, home+"/runner", "6 local")
	runCmd(t, 1, "", "git", "show-ref", "--verify", "--quiet", "refs/remotes/origin/stale")
	t.Chdir("../runner/sub")
	for _, answer := range []string{"n\n", "y\n"} {
		got := runCLI(t, 0, answer, "wt", "purge", "--branches")
		checkContains(t, got.out, "old/plain\t2020-01-01", "old/tagged\t2020-01-01", "old/no-reflog\t2020-01-01",
			"old/worktree\t2020-01-01\tworktree: "+home+"/old", "(detached)\t2020-01-01\tworktree: "+home+"/detached", "5 local")
		checkContains(t, got.err, "Delete these? [y/N]")
		for _, dir := range []string{"old", "detached"} {
			if exists(t, home+"/"+dir+"/draft") != (answer == "n\n") {
				t.Fatal("wrong removal after", answer, dir)
			}
		}
	}
	checkEqual(t, gitRun(t, "for-each-ref", "--format=%(refname:lstrip=2)", "refs/heads"),
		"locked\nmaster\nopen/tagged\nstack-base\ntoday\nused-by-main")
	checkEqual(t, gitRun(t, "tag"), "old/tagged\nopen/tagged")
	for _, dir := range []string{"locked", "open-tagged", "today", "recent", "runner/sub"} {
		checkEqual(t, readFile(t, home+"/"+dir+"/draft"), "draft")
	}
	checkEqual(t, runCLI(t, 0, "", "wt", "purge", "--branches", "-y").out, "No local branches or worktrees matched.\n")
}

func TestBranchPurgeProtectsNestedAndCurrent(t *testing.T) {
	for _, head := range []string{"--detach", "-bcurrent"} {
		t.Run(head, func(t *testing.T) {
			home := setupPurge(t)
			gitPast(t, "worktree", "add", "-q", head, "../link/wt")
			movePath(t, "../link", "../real")
			linkPath(t, "real", "../link")
			gitPast(t, "worktree", "add", "-qb", "outer", "../outer")
			gitRun(t, "worktree", "add", "-q", "--detach", "../outer/sub/inner")
			gitRun(t, "worktree", "lock", "../outer/sub/inner")
			writeFile(t, "../outer/sub/inner/draft", "inner")
			gitPast(t, "worktree", "add", "-qb", "redirected", "../redirected")
			writeFile(t, "../redirected/draft", "redirected")
			redirectWorktree(t, "../redirected")
			t.Chdir("../link/wt")
			writeFile(t, "draft", "current")
			runCLI(t, 0, "", "wt", "purge", "--branches", "-y")
			checkEqual(t, readFile(t, home+"/real/wt/draft"), "current")
			checkEqual(t, readFile(t, home+"/outer/sub/inner/draft"), "inner")
			gitRun(t, "show-ref", "--verify", "refs/heads/outer")
			checkEqual(t, readFile(t, home+"/redirected/draft"), "redirected")
			gitRun(t, "show-ref", "--verify", "refs/heads/redirected")
		})
	}
}

func TestBranchPurgeCutoff(t *testing.T) {
	setupPurge(t)
	const days = 10
	date := time.Now().AddDate(0, 0, -days).Format(time.RFC3339)
	runCmd(t, 0, "", "env", "GIT_COMMITTER_DATE="+date, "git", "branch", "ten-days")
	gitPast(t, "branch", "recent-commit", gitRun(t, "commit-tree", "-m", "recent", "HEAD^{tree}"))
	gitPast(t, "branch", "new-checkout")
	gitRun(t, "worktree", "add", "-q", "../new", "new-checkout")
	writeFile(t, "../new/draft", "draft")
	runCLI(t, 0, "", "wt", "purge", "--branches", "--weeks", "2", "--yes")
	gitRun(t, "show-ref", "--verify", "refs/heads/ten-days")
	runCmd(t, 1, "", "git", "show-ref", "--verify", "--quiet", "refs/heads/old/plain")
	runCLI(t, 0, "", "wt", "purge", "--branches", "--weeks", "1", "-y")
	runCmd(t, 1, "", "git", "show-ref", "--verify", "--quiet", "refs/heads/ten-days")
	gitRun(t, "show-ref", "--verify", "refs/heads/recent-commit")
	checkEqual(t, readFile(t, "../new/draft"), "draft")
	checkEqual(t, runCLI(t, 0, "", "wt", "purge", "--branches").out, "0 local branch(es) or worktree(s) matched.\n")
}

func TestBranchPurgeRejectsInvalidArgumentsBeforeFetch(t *testing.T) {
	setupPurge(t)
	gitRun(t, "update-ref", "refs/remotes/origin/stale", "HEAD")
	for _, weeks := range []string{"0", "-1", "01", "abc", "18446744073709551615"} {
		runCLI(t, 2, "", "wt", "purge", "--branches", "-y", "--weeks", weeks)
	}
	for _, args := range []string{
		"purge --branches --remote", "purge -y", "purge --weeks 2", "purge -y --weeks",
		"purge -y extra", "purge --remote extra", "purge --remote --weeks 2",
		"clean -y", "clean --remote -y", "purge-remote -y",
	} {
		runCLI(t, 2, "", append([]string{"wt"}, strings.Fields(args)...)...)
	}

	gitRun(t, "show-ref", "--verify", "refs/remotes/origin/stale")
	gitRun(t, "show-ref", "--verify", "refs/heads/old/plain")
}

func TestBranchPurgeChecksOrigin(t *testing.T) {
	setupPurge(t)
	gitRun(t, "config", "remote.origin.followRemoteHEAD", "never")
	gitRun(t, "push", "-q", "origin", "master:trunk")
	gitPast(t, "branch", "trunk", "old/plain")
	gitRun(t, "-C", "../origin.git", "symbolic-ref", "HEAD", "refs/heads/trunk")
	runCLI(t, 0, "", "wt", "purge", "--branches", "-y")
	gitRun(t, "show-ref", "--verify", "refs/heads/trunk")
	checkEqual(t, gitRun(t, "symbolic-ref", "refs/remotes/origin/HEAD"), "refs/remotes/origin/trunk")
	orphan := gitRun(t, "-C", "../origin.git", "commit-tree", "-m", "orphan", "HEAD^{tree}")
	gitRun(t, "-C", "../origin.git", "update-ref", "--no-deref", "HEAD", orphan)
	runCLI(t, 1, "", "wt", "purge", "--branches", "-y")
	gitRun(t, "remote", "set-url", "origin", "../missing.git")
	runCLI(t, 128, "", "wt", "purge", "--branches", "-y")
	gitRun(t, "show-ref", "--verify", "refs/heads/trunk")
}
