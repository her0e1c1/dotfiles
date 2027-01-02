package cli_test

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
)

func checkGoRows(t *testing.T, flags string, want ...string) {
	t.Helper()
	stub(t, "fzf", `cat >"$HOME/candidates"; exit 130`)
	runCLI(t, 130, "", append([]string{"go"}, strings.Fields(flags)...)...)
	checkEqual(t, readFile(t, filepath.Join(os.Getenv("HOME"), "candidates")), strings.Join(want, "\x00"))
	stubPicker(t)
}

func TestGoDirectories(t *testing.T) {
	home := setupCLI(t)
	stubNavigation(t)
	root := home + "/my repo"
	newGitRepo(t, root, "main")
	mkdir(t, root+"/src")
	writeFile(t, ".config/my/dirs", root+"/src\n"+root+"\n"+root+"/gone\n"+root+"/src\n")
	runCLI(t, 130, "", "go", "my", "repo")
	repo, sub := "[repo] main  clean\t"+root, "[dir]\t"+root+"/src"
	checkEqual(t, readFile(t, "candidates"), repo+"\x00"+sub)
	args := readFile(t, "args")
	checkContains(t, args, "my repo", "ctrl-v:toggle-preview", "Ctrl-V: preview", "ctrl-y")
	if strings.Contains(strings.ToLower(args), "ctrl-p:") {
		t.Fatal(args)
	}
	for row, path := range map[string]string{repo: root, sub: root + "/src"} {
		writeFile(t, "selection", "\x00"+row+"\x00")
		got := runCmd(t, 0, "", "bash", "-ec", `eval "$(my init bash)"; my go; pwd -P`)
		checkEqual(t, got.out, path+"\n")
	}
	t.Chdir(root)
	checkGoRows(t, "", sub)
	t.Chdir("src")
	checkGoRows(t, "", repo)
}

func TestGoFile(t *testing.T) {
	home := setupCLI(t)
	stubNavigation(t)
	writeFile(t, "first", "")
	writeFile(t, "my notes", "")
	writeFile(t, ".config/my/files", home+"/first\n"+home+"/gone\n"+home+"/my notes\n")
	for _, row := range []string{"\x00[file]\t" + home + "/gone", "ctrl-x\x00[file]\t" + home + "/my notes"} {
		writeFile(t, "selection", row+"\x00")
		checkEqual(t, runCLI(t, 1, "", "go").err, "Unexpected selection from fzf.\n")
	}
	t.Setenv("EDITOR", "echo")
	writeFile(t, "selection", "\x00[file]\t"+home+"/my notes\x00")
	checkEqual(t, runCLI(t, 0, "", "go").out, home+"/my notes\n")
	checkEqual(t, readFile(t, ".config/my/files"), home+"/my notes\n"+home+"/first\n"+home+"/gone\n")
}

func TestGoCheckout(t *testing.T) {
	home := setupCLI(t)
	stubNavigation(t)
	newGitRepo(t, "shop", "main")
	t.Chdir("shop")
	gitRun(t, "switch", "-qc", "topic")
	dir := home + "/side\ttree"
	gitRun(t, "worktree", "add", "-qb", "linked", dir)
	writeFile(t, home+"/.config/my/dirs", dir+"\n")
	tree, branch := "[wt] linked  clean\t"+dir, "[branch]\tmain"
	checkGoRows(t, "", tree, branch)
	for row, value := range map[string]string{tree: dir, branch: "main"} {
		writeFile(t, home+"/selection", "ctrl-y\x00"+row+"\x00")
		checkEqual(t, runCLI(t, 0, "", "go").out, "")
		checkEqual(t, readFile(t, home+"/clipboard"), value)
		checkEqual(t, gitRun(t, "branch", "--show-current"), "topic")
		checkAbsent(t, home+"/.config/my/files")
	}
	writeFile(t, home+"/selection", "\x00"+branch+"\x00")
	checkEqual(t, runCLI(t, 0, "", "go").out, home+"/shop/.worktrees/main\n")
	checkEqual(t, gitRun(t, "branch", "--show-current"), "topic")
	writeFile(t, home+"/selection", "\x00"+tree+"\x00")
	checkEqual(t, runCLI(t, 0, "", "go").out, dir+"\n")
}

func TestGoOrderFromLinkedCheckout(t *testing.T) {
	home := setupCLI(t)
	newGitRepo(t, "shop", "main")
	gitRun(t, "-C", "shop", "switch", "-qc", "topic")
	gitRun(t, "-C", "shop", "worktree", "add", "-qb", "linked", "../linked")
	gitRun(t, "-C", "shop", "worktree", "add", "-q", "--detach", "../review")
	gitRun(t, "init", "-qb", "main", "other")
	writeFile(t, ".config/my/dirs", home+"/review\n"+home+"/other\n"+home+"/shop\n")
	wrapGit(t, `if [[ " $* " == *" worktree list "* ]]; then echo list >>"$HOME/lists"; fi
exec "$REAL_GIT" "$@"`)
	t.Chdir("linked")
	checkGoRows(t, "", "[wt] (detached)  clean\t"+home+"/review", "[repo] main  clean\t"+home+"/other",
		"[repo] topic  clean\t"+home+"/shop", "[branch]\tmain")
	checkEqual(t, readFile(t, home+"/lists"), strings.Repeat("list\n", 2))
}

func TestGoHere(t *testing.T) {
	home := setupCLI(t)
	checkContains(t, runCLI(t, 1, "", "go", "--here").err, "inside a Git worktree")
	newGitRepo(t, "shop", "main")
	gitRun(t, "-C", "shop", "worktree", "add", "-q", "--detach", "../pr-42")
	gitRun(t, "init", "-q", "shop/nested")
	gitRun(t, "init", "-q", "shop-other")
	mkdir(t, "shop/src")
	writeFile(t, "pr-42/lib/ok", "")
	writeFile(t, "shop/nested/excluded", "")
	writeFile(t, "shop-other/excluded", "")
	linkPath(t, home+"/shop-other/excluded", "shop/src/link")
	writeFile(t, ".config/my/dirs", home+"/shop/src\n"+home+"/shop/nested\n"+home+"/shop-other\n")
	writeFile(t, ".config/my/files", home+"/shop/src/link\n"+home+"/shop/nested/excluded\n"+
		home+"/shop-other/excluded\n"+home+"/pr-42/lib/ok\n")
	t.Chdir("shop")
	gitRun(t, "switch", "-qc", "idle")
	gitRun(t, "switch", "-q", "main")
	checkGoRows(t, "--here", "[wt] (detached)  dirty (1)\t"+home+"/pr-42",
		"[dir]\t"+home+"/shop/src", "[file]\t"+home+"/pr-42/lib/ok", "[branch]\tidle")
}

func TestGoHereNewlines(t *testing.T) {
	home := setupCLI(t)
	newGitRepo(t, "two\nlines\n", "main")
	t.Chdir("two\nlines\n")
	gitRun(t, "worktree", "add", "-qb", "linked", "../side")
	checkGoRows(t, "--here", "[wt] linked  clean\t"+home+"/side")
}

func TestGoDirty(t *testing.T) {
	home := setupCLI(t)
	newGitRepo(t, "shop", "main")
	gitRun(t, "-C", "shop", "worktree", "add", "-qb", "feature", "../feature")
	writeFile(t, "shop/.git/info/exclude", ".env\n")
	writeFile(t, "feature/.env", "")
	writeFile(t, ".config/my/dirs", home+"/shop\n")
	checkContains(t, runCLI(t, 1, "", "go", "--dirty").err, "no other dirty worktrees")
	writeFile(t, "feature/new", "")
	writeFile(t, "feature/staged", "")
	gitRun(t, "-C", "feature", "add", "staged")
	gitRun(t, "init", "-qb", "other", "other")
	writeFile(t, "other/test", "")
	writeFile(t, ".config/my/dirs", home+"/shop\n"+home+"/other\n")
	checkGoRows(t, "--dirty", "[repo] other  dirty (1)\t"+home+"/other",
		"[wt] feature  dirty (2)\t"+home+"/feature")
	gitRun(t, "-C", "feature", "commit", "-qm", "sample")
	movePath(t, "feature/new", "feature/staged")
	writeFile(t, "feature/staged", "change")
	t.Chdir("shop")
	checkGoRows(t, "--dirty --here", "[wt] feature  dirty (1)\t"+home+"/feature")
}

func TestDestinationOutput(t *testing.T) {
	home := setupCLI(t)
	stubNavigation(t)
	root := home + "/my repo"
	newGitRepo(t, root, "main")
	writeFile(t, root+"/notes", "")
	writeFile(t, ".config/my/dirs", root+"\n")
	writeFile(t, "selection", "\x00[repo] main  dirty (1)\t"+root+"\x00")
	checkEqual(t, runCLI(t, 0, "", "go", "--ls", "--git-status").out, root+"\n")
	for flags, want := range map[string]string{
		"--ls":              "notes\n",
		"--git-status":      "## main\n?? notes\n",
		"--git-status --ls": "notes\n## main\n?? notes\n",
	} {
		got := runCmd(t, 0, "", "bash", "-ec", `eval "$(my init bash)"; my g `+flags+`; pwd -P`)
		checkEqual(t, got.out, want+root+"\n")
		checkEqual(t, got.err, "")
	}
	mkdir(t, "plain")
	writeFile(t, "plain/local", "")
	writeFile(t, ".config/my/dirs", home+"/plain\n")
	writeFile(t, "selection", "\n"+home+"/plain\n")
	got := runCmd(t, 0, "", "bash", "-ec", `eval "$(my init bash)"; my hd go --ls --git-status`)
	checkEqual(t, got.out, "local\n")
	checkEqual(t, got.err, "")
}
