package cli_test

import (
	"strings"
	"testing"
)

func TestWatchWorktree(t *testing.T) {
	home := setupCLI(t)
	newGitRepo(t, "repo", "main")
	t.Chdir("repo")
	writeFile(t, "data", "one\n")
	gitRun(t, "add", "data")
	gitRun(t, "commit", "-qm", "base")
	gitRun(t, "worktree", "add", "--detach", "../other tree")
	writeFile(t, "data", "two\n")
	gitRun(t, "add", "data")
	writeFile(t, "data", "two\nthree\n")
	writeFile(t, "new\nfile", "new")
	stub(t, "tmux", `printf '$1\tdev\t%s/repo\t1\t2\t1\t321\tvim\t\n' "$HOME"`)
	out := runCLI(t, 0, "", "watch", "worktree", "--once").out
	checkContains(t, out, "/repo [main] 1 modified 1 untracked +2 -1", "tmux attached",
		"/other tree [(detached)] clean  tmux -")
	checkContains(t, runTTY(t, "\x1b[B\r", "watch", "worktree"), home+"/other tree")
	t.Setenv("GIT_PAGER", "cat")
	checkContains(t, runTTY(t, "d", "watch", "worktree"), "+three")
}

func TestWatchHere(t *testing.T) {
	home := setupCLI(t)
	newGitRepo(t, "repo", "main")
	newGitRepo(t, "repo/nested", "nested")
	mkdir(t, "repo/src")
	t.Chdir("repo/src")
	stub(t, "tmux", `printf '$1\tdev\t%s/repo\t1\t2\t0\t321\tvim\t\n' "$HOME"`)
	stub(t, "lsof", `case "$*" in
 *' -t '*) echo 12;;
 *cwd*) printf 'p12\0\nfcwd\0n%s/repo/src\0\np13\0\nfcwd\0n%s/repo/nested\0\n' "$HOME" "$HOME";;
 *) printf 'p12\ncnode\nn*:3000\np13\ncother\nn*:4000\n';;
 esac`)
	stub(t, "docker", `case "$1" in
 context) echo 'default unix:///docker.sock';;
 ps) echo id;;
 container)
 echo '{"id":"12","name":"/api","state":"running","health":"healthy","directory":"'"$HOME"'/repo"}'
 echo '{"id":"13","name":"/other","state":"running","directory":"'"$HOME"'/repo/nested"}';;
 esac`)
	writeFile(t, home+"/.config/my/traefik/routes.json", `{"routes":[
 {"root":"`+home+`/repo","host":"shop.localhost","port":"3000"},
 {"root":"`+home+`/repo/nested","host":"other.localhost","port":"4000"}]}`)
	out := runCLI(t, 0, "", "watch", "--here", "--once").out
	checkContains(t, out, "GIT", "[main]", "PORTS    3000  node", "DOCKER   api  healthy",
		"TRAEFIK  shop.localhost", "TMUX     detached  vim")
	if strings.Contains(out, "other") || strings.Contains(out, "4000") {
		t.Fatal(out)
	}
	stubPicker(t)
	runTTY(t, "\x1b[B\r", "watch", "--here")
	checkContains(t, readFile(t, home+"/candidates"), "PID 12", "3000")
	stub(t, "fzf", "grep '^logs'")
	stub(t, "docker", `case "$1" in
context) echo 'default unix:///docker.sock';;
ps) echo id;;
container) echo '{"id":"12","name":"/api","state":"running","directory":"'"$HOME"'/repo"}';;
logs) exit 130;;
esac`)
	if code := exitTTY(t, "\x1b[B\x1b[B\r", "watch", "--here"); code != 130 {
		t.Errorf("followed logs exited %d, want 130", code)
	}
	stub(t, "docker", "exit 1")
	checkContains(t, runCLI(t, 0, "", "watch", "--once", "--here").out, "DOCKER   unavailable", "shop.localhost")
}

func TestWatchCommand(t *testing.T) {
	setupCLI(t)
	out := runCLI(t, 0, "", "watch", "--once", "-n", "0.25", "--", "printf", "%s\n", "two words", "--here", "$(echo no)")
	checkEqual(t, out.out, "two words\n--here\n$(echo no)\n")
	runCLI(t, 7, "", "watch", "--once", "--", "sh", "-c", "exit 7")
	runCLI(t, 1, "", "watch", "-n", "0", "--once", "--", "true")
	runCLI(t, 2, "", "watch", "worktree", "--here")
	runCLI(t, 2, "", "watch", "--")
}
