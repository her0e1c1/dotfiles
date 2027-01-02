package cli_test

import (
	"os"
	"strings"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"github.com/her0e1c1/dotfiles/my/internal/app"
)

func TestGitRootDiagnostics(t *testing.T) {
	setupCLI(t)
	stub(t, "git", "echo 'no repository' >&2; exit 42")
	checkEqual(t, runCLI(t, 42, "", "worktree", "list").err, "no repository\n")
	checkEqual(t, runCLI(t, 1, "", "tmux", "new", ".").err,
		"my tmux: run inside a Git worktree to use a branch or .\n")
}

func TestWorktreeRootWithTrailingNewline(t *testing.T) {
	root := setupCLI(t) + "/project\n"
	newGitRepo(t, root, "main")
	t.Chdir(root)
	checkContains(t, squeeze(wt(t, "list")), "* main clean ")
}

func squeeze(text string) string {
	return strings.Join(strings.Fields(text), " ")
}

func setupWorktree(t *testing.T) string {
	t.Helper()
	dir := setupCLI(t) + "/parent dir/main"
	newGitRepo(t, dir, "master")
	t.Chdir(dir)
	return dir + "/.worktrees/"
}

func wt(t *testing.T, args ...string) string {
	t.Helper()
	return strings.TrimSuffix(runCLI(t, 0, "", append([]string{"wt"}, args...)...).out, "\n")
}

func TestWorktreeCreate(t *testing.T) {
	root := setupWorktree(t)
	topic := root + "feat/topic"
	writeFile(t, ".env", "main")
	checkEqual(t, wt(t, "feat/topic"), topic)
	checkAbsent(t, topic+"/.env")
	checkEqual(t, wt(t, "feat/topic"), topic)
	checkEqual(t, gitRun(t, "config", "branch.feat/topic.base"), "master")
	checkEqual(t, gitRun(t, "-C", topic, "branch", "--show-current"), "feat/topic")
	for _, path := range []string{root, root + "feat"} {
		if fi, err := os.Stat(path); err != nil || fi.Mode().Perm() != 0o700 {
			t.Errorf("expected private directory %s: %v, %v", path, fi, err)
		}
	}
	t.Chdir(topic)
	gitRun(t, "commit", "-qm", "second", "--allow-empty")
	writeFile(t, ".env", "parent")
	writeFile(t, "mise.local.toml", "tools")
	child := wt(t, "-c", "child")
	checkEqual(t, child, root+"child")
	checkEqual(t, gitRun(t, "config", "branch.child.base"), "feat/topic")
	checkEqual(t, gitRun(t, "-C", child, "rev-parse", "HEAD"), gitRun(t, "rev-parse", "HEAD"))
	writeFile(t, ".env", "changed")
	wt(t, "-c", "child")
	checkEqual(t, readFile(t, child+"/.env"), "parent")
	checkEqual(t, readFile(t, child+"/mise.local.toml"), "tools")
	if fi, err := os.Stat(child + "/.env"); err != nil || fi.Mode().Perm() != 0o600 {
		t.Errorf("expected private settings: %v, %v", fi, err)
	}
}

func TestWorktreeStaysIgnored(t *testing.T) {
	setupWorktree(t)
	exclude := ".git/info/exclude"
	writeFile(t, exclude, "*.log")
	topic := wt(t, "feat/topic")
	checkEqual(t, readFile(t, exclude), "*.log\n/.worktrees/\n")
	t.Chdir(topic)
	wt(t, "child")
	checkContains(t, runCLI(t, 1, "", "go", "--dirty").err, "no other dirty worktrees")
	checkEqual(t, readFile(t, "../../../"+exclude), "*.log\n/.worktrees/\n")
}

func TestWorktreeKeepsExistingIgnoreRules(t *testing.T) {
	setupWorktree(t)
	writeFile(t, ".git/info/exclude", "")
	writeFile(t, os.Getenv("HOME")+"/.config/git/ignore", ".worktrees/\n")
	t.Setenv("XDG_CONFIG_HOME", "")
	wt(t, "topic")
	checkEqual(t, readFile(t, ".git/info/exclude"), "")
}

func TestWorktreeBranchSources(t *testing.T) {
	root := setupWorktree(t)
	originRef(t, "remote-only")
	gitRun(t, "branch", "local")
	local := wt(t, "local")
	checkEqual(t, gitRun(t, "-C", local, "branch", "--show-current"), "local")
	runCmd(t, 1, "", "git", "config", "branch.local.base")
	remote := wt(t, "remote-only")
	checkEqual(t, gitRun(t, "-C", remote, "rev-parse", "--abbrev-ref", "@{upstream}"), "origin/remote-only")
	gitRun(t, "switch", "-q", "--detach")
	checkEqual(t, wt(t, "topic"), root+"topic")
	runCmd(t, 1, "", "git", "config", "branch.topic.base")
}

func TestWorktreeSuffix(t *testing.T) {
	root := setupWorktree(t)
	originRef(t, "topic")
	gitRun(t, "branch", "topic")
	gitRun(t, "commit", "-qm", "second", "--allow-empty")
	dir := wt(t, "-s", "topic")
	name := gitRun(t, "-C", dir, "branch", "--show-current")
	if !strings.HasPrefix(name, "topic-") || len(name) != len("topic-xxx") {
		t.Fatal("wrong branch suffix", name)
	}
	checkEqual(t, dir, root+name)
	checkEqual(t, gitRun(t, "-C", dir, "rev-parse", "HEAD"), gitRun(t, "rev-parse", "master"))
	checkEqual(t, gitRun(t, "config", "branch."+name+".base"), "master")
	runCmd(t, 1, "", "git", "config", "branch."+name+".remote")
	cmd := app.Command(shell.New(nil))
	cmd.SetArgs([]string{"worktree", "--suffix", "topic/blocked"})
	if err := cmd.ExecuteContext(t.Context()); err == nil {
		t.Fatal("reserved a blocked branch")
	}
	if entries, err := os.ReadDir(root + "topic"); err != nil || len(entries) != 0 {
		t.Errorf("failed reservation left entries %v, %v", entries, err)
	}
}

func TestWorktreeRejectsUnsafePaths(t *testing.T) {
	root := setupWorktree(t)
	for _, args := range []string{"-s", "-c", "one two", "-x one"} {
		runCLI(t, 2, "", append([]string{"w"}, strings.Fields(args)...)...)
	}
	for _, args := range []string{"..", "-s ../outside/topic", "feat/bad..name"} {
		runCLI(t, 1, "", append([]string{"w"}, strings.Fields(args)...)...)
	}
	checkAbsent(t, ".worktrees", "outside")
	checkEqual(t, wt(t, "go", "master"), gitRun(t, "rev-parse", "--show-toplevel"))
	checkAbsent(t, root+"master")
	mkdir(t, root+"master")
	checkEqual(t, wt(t, "go", "master"), gitRun(t, "rev-parse", "--show-toplevel"))
	if !exists(t, root+"master") {
		t.Fatal("removed preexisting directory")
	}
	mkdir(t, "elsewhere")
	linkPath(t, "../elsewhere", root+"feat")
	runCLI(t, 1, "", "wt", "feat/topic")
	checkAbsent(t, "elsewhere/topic")
	t.Chdir("..")
	runCLI(t, 128, "", "wt", "topic")
	checkAbsent(t, ".worktrees")
}

func TestWorktreePartialFailures(t *testing.T) {
	root := setupWorktree(t)
	linkPath(t, ".env", ".env")
	got := runCLI(t, 1, "", "w", "-c", "topic")
	checkContains(t, got.err, ".env")
	checkEqual(t, got.out, "")
	checkAbsent(t, root+"topic/.env")
	checkEqual(t, gitRun(t, "config", "branch.topic.base"), "master")
	movePath(t, ".env", "loop")
	writeFile(t, ".env", "private")
	writeFile(t, ".git/config.lock", "")
	cmd := app.Command(shell.New(nil))
	cmd.SetArgs([]string{"worktree", "--copy-config", "other"})
	if err := cmd.ExecuteContext(t.Context()); err == nil {
		t.Fatal("ignored a locked config")
	}
	checkEqual(t, readFile(t, root+"other/.env"), "private")
	checkEqual(t, gitRun(t, "-C", root+"other", "branch", "--show-current"), "other")
}

func TestWorktreeNavigation(t *testing.T) {
	root := setupWorktree(t)
	dir := wt(t, "--", "list")
	writeFile(t, dir+"/draft", "editing")
	got := runCmd(t, 0, "", "bash", "-ec", `eval "$(my init bash)"; my wt -- list; pwd -P; my wt list`)
	checkContains(t, got.out, dir+"\n", "master", "first", "main/.worktrees/list")
	checkContains(t, squeeze(got.out), "* list dirty ")
	stubNavigation(t)
	runCLI(t, 130, "", "w")
	checkEqual(t, squeeze(readFile(t, os.Getenv("HOME")+"/candidates")), dir+" list dirty "+squeeze(root+"list"))
	checkContains(t, readFile(t, os.Getenv("HOME")+"/args"), "Enter: go   Ctrl-V: preview   Ctrl-Y: copy path or branch\n")
	row := readFile(t, os.Getenv("HOME")+"/candidates")
	writeFile(t, os.Getenv("HOME")+"/selection", "ctrl-y\x00"+row+"\x00")
	runCLI(t, 0, "", "w")
	checkEqual(t, readFile(t, os.Getenv("HOME")+"/clipboard"), dir)
	stub(t, "fzf", `printf '\0'; cat`)
	for _, args := range [][]string{{"w", "go"}, {"w"}, {"wt"}, {"worktree"}} {
		checkEqual(t, runCLI(t, 0, "", args...).out, dir+"\n")
	}
}

func TestWorktreeNamedActions(t *testing.T) {
	root := setupWorktree(t)
	gitRun(t, "worktree", "add", "-qb", "feat/topic", "../external")
	external := gitRun(t, "-C", "../external", "rev-parse", "--show-toplevel")
	checkEqual(t, wt(t, "go", "feat/topic"), external)
	checkEqual(t, wt(t, "feat/topic"), external)
	checkAbsent(t, root+"feat/topic")
	checkEqual(t, wt(t, "go", "list"), root+"list")
	gitRun(t, "-C", root+"list", "switch", "-qc", "renamed")
	runCLI(t, 1, "", "wt", "go", "list")
	writeFile(t, root+"list/draft", "local")
	for _, name := range []string{"master", "renamed", "feat", "list", ""} {
		runCLI(t, 1, "y\n", "wt", "rm", name)
	}
	checkEqual(t, readFile(t, root+"list/draft"), "local")
	gitRun(t, "-C", external, "commit", "-qm", "pending", "--allow-empty")
	checkContains(t, runCLI(t, 0, "n\n", "wt", "rm", "feat/topic").err, external, "[y/N]")
	runCLI(t, 0, "y\n", "wt", "rm", "feat/topic")
	checkAbsent(t, external)
	gitRun(t, "show-ref", "--verify", "refs/heads/feat/topic")
}

func TestWorktreeRemoval(t *testing.T) {
	root := setupWorktree(t)
	checkEqual(t, runCLI(t, 0, "", "wt", "clean").err, "No eligible worktrees.\n")
	gitRun(t, "worktree", "lock", wt(t, "locked"))
	writeFile(t, wt(t, "dirty")+"/untracked", "draft")
	writeFile(t, ".git/info/exclude", ".env\n")
	writeFile(t, wt(t, "ignored")+"/.env", "local")
	gitRun(t, "-C", wt(t, "detached"), "switch", "-q", "--detach")
	for _, name := range []string{"one", "two", "three"} {
		gitRun(t, "-C", wt(t, name), "commit", "-qm", name, "--allow-empty")
	}
	t.Chdir(wt(t, "current"))
	stubPicker(t)
	runCLI(t, 130, "", "w", "rm")
	home := os.Getenv("HOME")
	checkContains(t, readFile(t, home+"/args"), "--multi", "Tab: select multiple")
	rows := strings.Split(readFile(t, home+"/candidates"), "\x00")
	if len(rows) != 4 {
		t.Fatalf("eligible: %q", rows)
	}
	for i, name := range []string{"ignored", "one", "three", "two"} {
		checkContains(t, rows[i], root+name)
	}
	writeFile(t, home+"/selection", rows[3]+"\x00"+rows[1]+"\x00")
	checkWriteFailure(t, "y\n", 2, "wt", "rm")
	preview := runCLI(t, 0, "n\n", "wt", "rm").err
	checkContains(t, squeeze(preview), squeeze(rows[3])+" "+squeeze(rows[1]), "[y/N]")
	if strings.Contains(preview, "three") {
		t.Fatal(preview)
	}
	runCLI(t, 0, "y\n", "wt", "rm")
	checkAbsent(t, root+"one", root+"two")
	for _, name := range []string{"one", "two", "three"} {
		gitRun(t, "show-ref", "--verify", "refs/heads/"+name)
	}
	stub(t, "fzf", `cat; mkdir ../ignored/cache; touch ../ignored/cache/.env`)
	checkContains(t, runCLI(t, 1, "y\n", "wt", "rm").err, "worktree changed")
	checkEqual(t, readFile(t, root+"ignored/.env"), "local")
	checkAbsent(t, root+"three")
}

func TestWorktreeCleanMerged(t *testing.T) {
	root := setupWorktree(t)
	wt(t, "one")
	wt(t, "two")
	writeFile(t, wt(t, "dirty")+"/draft", "editing")
	gitRun(t, "-C", wt(t, "pending"), "commit", "-qm", "pending", "--allow-empty")
	t.Chdir(wt(t, "current"))
	stubMergedPRs(t, "[]")
	stub(t, "fzf", "exit 1")
	for _, answer := range []string{"", "\n", "n\n", "y\n"} {
		preview := runCLI(t, 0, answer, "wt", "clean").err
		checkContains(t, preview, root+"one", root+"two", "[y/N]")
		if strings.Contains(preview, "pending") || strings.Contains(preview, "dirty") ||
			strings.Contains(preview, "current") {
			t.Fatal(preview)
		}
	}
	checkAbsent(t, root+"one", root+"two")
	checkEqual(t, readFile(t, root+"dirty/draft"), "editing")
	checkEqual(t, gitRun(t, "-C", root+"pending", "branch", "--show-current"), "pending")
	gitRun(t, "show-ref", "--verify", "refs/heads/one")
}

func stubMergedPRs(t *testing.T, merged string) {
	t.Helper()
	t.Setenv("GH_REPO", "someone/else")
	writeFile(t, os.Getenv("HOME")+"/merged", merged)
	stub(t, "gh", `echo "$*" >>"$HOME/requests"
[[ $* == 'pr list --state merged --limit 1000 --json headRefName,headRefOid' && -z $GH_REPO ]] || exit 1
cat "$HOME/merged"`)
}

func commitIn(t *testing.T, dir string) string {
	t.Helper()
	gitRun(t, "-C", dir, "commit", "-qm", "work", "--allow-empty")
	return gitRun(t, "-C", dir, "rev-parse", "HEAD")
}

func TestWorktreeCleanMergedPullRequests(t *testing.T) {
	root := setupWorktree(t)
	squashed := commitIn(t, wt(t, "squashed"))
	continued := commitIn(t, wt(t, "continued"))
	commitIn(t, root+"continued")
	gitRun(t, "worktree", "add", "-qb", "renamed", root+"renamed", "squashed")
	stubMergedPRs(t, `[{"headRefName":"squashed","headRefOid":"`+squashed+`"},
{"headRefName":"continued","headRefOid":"`+continued+`"}]`)
	preview := runCLI(t, 0, "y\n", "wt", "clean").err
	checkContains(t, preview, root+"squashed")
	if strings.Contains(preview, "continued") || strings.Contains(preview, "renamed") {
		t.Error(preview)
	}
	checkAbsent(t, root+"squashed")
	checkEqual(t, gitRun(t, "rev-parse", "refs/heads/squashed"), squashed)
	for _, name := range []string{"continued", "renamed"} {
		checkEqual(t, gitRun(t, "-C", root+name, "branch", "--show-current"), name)
	}
	checkEqual(t, readFile(t, os.Getenv("HOME")+"/requests"),
		"pr list --state merged --limit 1000 --json headRefName,headRefOid\n")
}

func TestWorktreeCleanWithoutPullRequests(t *testing.T) {
	root := setupWorktree(t)
	for _, body := range []string{"echo offline >&2; exit 1", "echo '<html>'"} {
		stub(t, "gh", body)
		wt(t, "ancestor")
		for _, name := range []string{"first", "second"} {
			commitIn(t, wt(t, name))
		}
		got := runCLI(t, 0, "y\n", "wt", "clean").err
		if count := strings.Count(got, "cannot read merged pull requests"); count != 1 {
			t.Errorf("%d warnings in %q", count, got)
		}
		checkAbsent(t, root+"ancestor")
		for _, name := range []string{"first", "second"} {
			checkEqual(t, gitRun(t, "-C", root+name, "branch", "--show-current"), name)
		}
	}
}

func TestWorktreeCleanSkipsNeedlessRequest(t *testing.T) {
	root := setupWorktree(t)
	wt(t, "ancestor")
	commitIn(t, wt(t, "dirty"))
	writeFile(t, root+"dirty/draft", "editing")
	commitIn(t, wt(t, "current"))
	t.Chdir(root + "current")
	stubMergedPRs(t, "[]")
	runCLI(t, 0, "y\n", "wt", "clean")
	checkAbsent(t, root+"ancestor", os.Getenv("HOME")+"/requests")
}

func TestWorktreeIgnoredFiles(t *testing.T) {
	root := setupWorktree(t)
	writeFile(t, ".git/info/exclude", "*.env\nbin/\n")
	wt(t, "plain")
	topic := wt(t, "topic")
	writeFile(t, topic+"/設定.env", "local")
	writeFile(t, topic+"/bin/tool", "built")
	checkContains(t, squeeze(wt(t, "list")), "topic clean ")
	stub(t, "fzf", "cat")
	for _, action := range []string{"rm", "clean"} {
		preview := runCLI(t, 0, "n\n", "wt", action).err
		checkContains(t, squeeze(preview), "plain topic clean "+squeeze(topic)+
			" Ignored files that will be deleted: bin/, 設定.env Remove")
		checkEqual(t, readFile(t, topic+"/設定.env"), "local")
	}
	runCLI(t, 0, "y\n", "wt", "clean")
	checkAbsent(t, root+"plain", topic)
}

func TestWorktreeKeepsNestedWorktrees(t *testing.T) {
	root := setupWorktree(t)
	writeFile(t, ".git/info/exclude", "cache/\n")
	outer := wt(t, "outer")
	writeFile(t, outer+"/cache/data", "cached")
	stub(t, "fzf", `cat; git worktree add -qb inner .worktrees/outer/cache/inner`)
	checkContains(t, runCLI(t, 1, "y\n", "wt", "rm").err, "worktree changed")
	stub(t, "fzf", "cat")
	for _, action := range []string{"rm", "clean"} {
		preview := runCLI(t, 0, "n\n", "wt", action).err
		checkContains(t, preview, root+"outer/cache/inner")
		if strings.Contains(preview, outer+`"`) {
			t.Error(preview)
		}
	}
	checkEqual(t, readFile(t, outer+"/cache/data"), "cached")
}

func TestWorktreeRemovalProtected(t *testing.T) {
	setupWorktree(t)
	for _, tree := range []string{"current ../link/current", "redirected ../redirected", "plain ../plain"} {
		branch, path, _ := strings.Cut(tree, " ")
		gitRun(t, "worktree", "add", "-qb", branch, path)
	}
	redirectWorktree(t, "../redirected")
	movePath(t, "../link", "../real")
	linkPath(t, "real", "../link")
	t.Chdir("../link/current")
	stubMergedPRs(t, "[]")
	stub(t, "fzf", "cat")
	for _, action := range []string{"rm", "clean"} {
		preview := runCLI(t, 0, "n\n", "wt", action).err
		checkContains(t, preview, "plain")
		if strings.Contains(preview, "current") || strings.Contains(preview, "redirected") {
			t.Error(action, preview)
		}
	}
	runCLI(t, 0, "y\n", "wt", "rm")
	checkAbsent(t, "../../plain")
	for _, path := range []string{"real/current", "redirected"} {
		if !exists(t, "../../"+path) {
			t.Error("missing", path)
		}
	}
}

func TestWorktreeCurrentBelowSymlink(t *testing.T) {
	setupWorktree(t)
	gitRun(t, "worktree", "add", "-qb", "current", "../link/current")
	movePath(t, "../link", "../real")
	linkPath(t, "real", "../link")
	t.Chdir("../link/current")
	checkContains(t, runCLI(t, 0, "", "wt", "list").out, "* current")
	checkContains(t, runCLI(t, 0, "", "watch", "worktree", "--once").out, "* real/current [current]")
	checkContains(t, runCLI(t, 0, "", "watch", "--once", "--here").out, "[current]")
	stub(t, "fzf", `cat >"$HOME/candidates"; exit 130`)
	runCLI(t, 130, "", "wt", "go")
	if got := readFile(t, os.Getenv("HOME")+"/candidates"); strings.Contains(got, "current") {
		t.Error(got)
	}
}

func TestWorktreePurge(t *testing.T) {
	setupWorktree(t)
	gitRun(t, "worktree", "add", "-qb", "topic", "../dirty tree")
	writeFile(t, "../dirty tree/draft", "local")
	gitRun(t, "worktree", "add", "-q", "--detach", "../detached")
	runCLI(t, 2, "y\n", "wt", "purge", "extra")
	for _, answer := range []string{"", "\n", "n\n", "yes\n"} {
		got := runCLI(t, 0, answer, "wt", "purge")
		checkContains(t, got.out, "Secondary worktrees to purge:", "detached", "dirty tree")
		checkEqual(t, got.err, "Local changes, untracked files and ignored files will be lost.\n"+
			"Purge these worktrees? [y/N] ")
		checkEqual(t, readFile(t, "../dirty tree/draft"), "local")
	}
	runCLI(t, 0, "Y\n", "worktree", "purge")
	checkAbsent(t, "../dirty tree", "../detached")
	gitRun(t, "show-ref", "--verify", "refs/heads/topic")
	checkEqual(t, wt(t, "purge"), "No secondary worktrees to purge.")
}

func TestWorktreePurgeProtected(t *testing.T) {
	setupWorktree(t)
	for _, path := range []string{"link/wt", "locked", "missing", "outer", "outer/inner", "redirected"} {
		gitRun(t, "worktree", "add", "-q", "--detach", "../"+path)
	}
	redirectWorktree(t, "../redirected")
	movePath(t, "../link", "../real")
	linkPath(t, "real", "../link")
	movePath(t, "../missing", "../moved")
	gitRun(t, "worktree", "lock", "../locked")
	t.Chdir("../link/wt")
	got := runCLI(t, 0, "y\n", "wt", "purge")
	checkContains(t, got.out, "outer/inner")
	checkAbsent(t, "../../outer/inner")
	for _, path := range []string{"real/wt", "main", "locked", "outer", "moved", "redirected"} {
		if !exists(t, "../../"+path) {
			t.Error("missing", path)
		}
	}
}

func TestWorktreePurgeRechecksLock(t *testing.T) {
	setupWorktree(t)
	gitRun(t, "worktree", "add", "-q", "--detach", "../target")
	gitRun(t, "worktree", "add", "-q", "--detach", "../unlocked")
	wrapGit(t, `"$REAL_GIT" "$@" || exit
if [[ $1 == worktree && $2 == list && ! -e ../target/locked ]]; then
  touch ../target/locked
  "$REAL_GIT" worktree lock ../target
fi`)
	checkContains(t, runCLI(t, 1, "y\n", "wt", "purge").err, "worktree changed")
	checkEqual(t, readFile(t, "../target/locked"), "")
	checkAbsent(t, "../unlocked")
}
