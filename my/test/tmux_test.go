package cli_test

import (
	"context"
	"errors"
	"os/exec"
	"slices"
	"strings"
	"testing"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/process"
)

type tmuxTest struct {
	t         *testing.T
	home, bin string
}

func setupTmux(t *testing.T) tmuxTest {
	t.Helper()
	bin, err := exec.LookPath("tmux")
	if err != nil {
		t.Fatal(err)
	}
	shell, err := exec.LookPath("bash")
	if err != nil {
		t.Fatal(err)
	}
	t.Setenv("TMPDIR", "/tmp")
	home := setupCLI(t)
	m := tmuxTest{t, home, bin}
	m.cleanupServer(home + "/server")
	t.Setenv("SHELL", shell)
	t.Setenv("HISTFILE", "")
	t.Setenv("REAL_TMUX", bin)
	t.Setenv("TERM", "xterm-256color")
	stub(t, "tmux", `exec "$REAL_TMUX" -f /dev/null -S "$HOME/server" "$@"`)
	stubNavigation(t)
	return m
}

func (m tmuxTest) cleanupServer(socket string) {
	m.t.Helper()
	m.t.Cleanup(func() {
		cmd := process.QuietCommand(context.WithoutCancel(m.t.Context()), m.bin, "-S", socket, "kill-server")
		if err := cmd.Run(); err != nil {
			if exit, ok := errors.AsType[*exec.ExitError](err); !ok || exit.ExitCode() != 1 {
				m.t.Error(err)
			}
		}
	})
}

func (m tmuxTest) cmd(args ...string) string {
	m.t.Helper()
	return strings.TrimSuffix(runCmd(m.t, 0, "", "tmux", args...).out, "\n")
}

func (m tmuxTest) session(name, path string) {
	m.t.Helper()
	m.cmd("new-session", "-d", "-s", name, "-c", path, "sleep", "90")
	m.waitFor(path, "display-message", "-pt", "="+name+":", "#{pane_current_path}")
}

func (m tmuxTest) tagged(name, path string) {
	m.t.Helper()
	m.session(name, m.home)
	m.cmd("set-option", "-t", name+":", "@my_worktree", path)
}

func (m tmuxTest) waitFor(want string, args ...string) {
	m.t.Helper()
	const deadline, interval = 5 * time.Second, 25 * time.Millisecond
	var got string
	var err error
	for until := time.Now().Add(deadline); time.Now().Before(until); time.Sleep(interval) {
		got, err = process.QuietOutput(m.t.Context(), "tmux", args...)
		if err == nil && slices.Contains(strings.Split(got, "\n"), want) {
			return
		}
	}
	m.t.Fatalf("waiting for tmux %v to contain %q, got %q, %v", args, want, got, err)
}

func (m tmuxTest) waitClient(target string) {
	m.t.Helper()
	field := "#{session_name}"
	if strings.HasPrefix(target, "%") {
		field = "#{pane_id}"
	}
	m.waitFor(target, "list-clients", "-F", field)
}

func (m tmuxTest) client(target string, args ...string) {
	m.t.Helper()
	driver := m.t.TempDir() + "/driver"
	m.cleanupServer(driver)
	cmd := append([]string{
		"-S", driver, "-f", "/dev/null", "new-session", "-d",
		"env", "-u", "TMUX", "-u", "TMUX_PANE",
	}, args...)
	runCmd(m.t, 0, "", m.bin, cmd...)
	m.waitClient(target)
}

func (m tmuxTest) choices(args ...string) string {
	m.t.Helper()
	runCLI(m.t, 130, "", append([]string{"t"}, args...)...)
	return readFile(m.t, m.home+"/candidates")
}

func (m tmuxTest) selectRow(rows, key, text string) {
	m.t.Helper()
	for row := range strings.SplitSeq(rows, "\x00") {
		if strings.Contains(row, text) {
			writeFile(m.t, m.home+"/selection", key+"\x00"+row+"\x00")
			return
		}
	}
	m.t.Fatalf("no %q in %q", text, rows)
}

func TestTmuxEmpty(t *testing.T) {
	m := setupTmux(t)
	for _, arg := range []string{"testing", "start"} {
		checkContains(t, runCLI(t, 2, "", "t", arg).err, "unknown command")
	}
	checkEqual(t, runCLI(t, 0, "", "t", "list").out, "No sessions.\n")
	checkEqual(t, runCLI(t, 0, "", "t", "purge").err, "No sessions.\n")
	checkContains(t, runCLI(t, 0, "", "t", "restore").err, "No saved worktrees")
	checkContains(t, runCLI(t, 1, "", "t", "go", "testing").err, "no other sessions")
	for _, args := range []string{"add .", "--here", "--elsewhere"} {
		got := runCLI(t, 1, "", append([]string{"t"}, strings.Fields(args)...)...)
		checkContains(t, got.err, "inside a Git worktree")
	}
	checkAbsent(t, "args")
	runCmd(t, 1, "", "tmux", "has-session")
	m.session("only", m.home)
	m.cmd("set-option", "-s", "exit-empty", "off")
	m.cmd("kill-session", "-t", "only")
	checkEqual(t, runCLI(t, 0, "", "t", "list").out, "No sessions.\n")
	stub(t, "tmux", `echo "connection failed" >&2; exit 1`)
	for _, action := range []string{"list", "purge"} {
		checkEqual(t, runCLI(t, 1, "", "t", action).err, "my tmux: connection failed\n")
	}
}

func TestTmuxOpenCurrent(t *testing.T) {
	m := setupTmux(t)
	newGitRepo(t, "shop", "main")
	t.Chdir("shop")
	for _, args := range []string{"--here --elsewhere", "go --elsewhere --here", "add --elsewhere topic", "add -e ."} {
		runCLI(t, 2, "", append([]string{"t"}, strings.Fields(args)...)...)
	}
	for _, scope := range []string{"--here", "--elsewhere"} {
		checkContains(t, runCLI(t, 1, "", "t", "go", scope).err, "no other sessions")
	}
	runCmd(t, 1, "", "tmux", "has-session")
	m.client("shop", "my", "t")
	checkEqual(t, m.cmd("show-options", "-qvt", "shop:", "@my_worktree"), m.home+"/shop")
	t.Setenv("TMUX_PANE", m.cmd("display-message", "-p", "#{pane_id}"))
	checkContains(t, runCLI(t, 1, "", "t").err, "no other visited repositories")
	checkContains(t, runCLI(t, 1, "", "t", "go", "shop").err, "no other sessions")
	checkContains(t, runCLI(t, 1, "", "t", "--panes").err, "no other panes")
	checkAbsent(t, m.home+"/args")
}

func TestTmuxOpensWithoutOtherSessions(t *testing.T) {
	m := setupTmuxShop(t)
	newGitRepo(t, "docs", "main")
	gitRun(t, "-C", "shop", "worktree", "add", "-qb", "feature", "../feature")
	writeFile(t, ".config/my/dirs", m.home+"/shop\n"+m.home+"/docs\n")
	m.tagged("feature", m.home+"/feature")
	m.session("scratch", m.home)
	scratch := m.cmd("display-message", "-pt", "scratch:", "#{pane_id}")
	t.Chdir("shop")
	m.client("shop", "TMUX_PANE="+scratch, "my", "t")
	checkEqual(t, m.worktree("shop"), m.home+"/shop")
	checkAbsent(t, m.home+"/args")
	m.cmd("kill-session", "-t", "scratch")
	writeFile(t, m.home+"/selection", m.home+"/docs\n")
	m.client("docs", "TMUX_PANE="+m.cmd("display-message", "-pt", "shop:", "#{pane_id}"), "my", "t")
	checkEqual(t, m.worktree("docs"), m.home+"/docs")
	checkEqual(t, readFile(t, m.home+"/candidates"), m.home+"/docs\n")
	checkEqual(t, m.cmd("list-sessions", "-F", "#{session_name}"), "docs\nfeature\nshop")
}

func TestTmuxListAndAttach(t *testing.T) {
	m := setupTmux(t)
	m.session("work", m.home)
	m.client("work", "my", "t")
	checkAbsent(t, "args", ".config/my/session")
	m.choices("go", "query")
	checkContains(t, readFile(t, "args"), "query")
	m.cmd("split-window", "-d", "-t", "work", "cat")
	m.cmd("new-window", "-d", "-t", "work", "tee")
	m.session("scratch", m.home)
	t.Setenv("TMUX_PANE", m.cmd("display-message", "-pt", "work", "#{pane_id}"))
	got := runCLI(t, 0, "", "t", "list").out
	checkContains(t, strings.Join(strings.Fields(got), " "), "SESSION STATUS WINDOWS LAST ACTIVE COMMANDS",
		"* work attached 2", "sleep", "cat", "tee", "scratch detached 1")
}

func TestTmuxSessionsByScope(t *testing.T) {
	m := setupTmux(t)
	newGitRepo(t, "shop", "main")
	gitRun(t, "-C", "shop", "worktree", "add", "-qb", "feat/login", "../feature")
	gitRun(t, "init", "-qb", "main", "shop/nested")
	mkdir(t, "shop/src")
	m.tagged("renamed", m.home+"/feature")
	m.session("manual", m.home)
	m.cmd("new-window", "-t", "manual", "-c", m.home+"/shop/src", "sleep", "90")
	m.session("outside", m.home+"/shop/nested")
	m.cmd("new-window", "-d", "-t", "outside", "-c", m.home+"/shop", "sleep", "90")
	t.Chdir("shop")
	checkCandidates(t, m.choices(), "manual", "outside")
	checkCandidates(t, m.choices("--worktree"), "renamed", "manual", "outside")
	checkCandidates(t, m.choices("go", "--here", "manual"), "manual")
	rows := m.choices("go", "--here", "--worktree")
	checkCandidates(t, rows, "renamed", "manual")
	for name, path := range map[string]string{"renamed": "/feature", "manual": "/shop/src"} {
		m.selectRow(rows, "ctrl-y", name)
		runCLI(t, 0, "", "t", "go", "--here", "--worktree")
		checkEqual(t, readFile(t, m.home+"/clipboard"), m.home+path)
	}
	checkEqual(t, m.cmd("list-clients"), "")
	checkAbsent(t, m.home+"/.config/my/session")
}

func checkCandidates(t *testing.T, rows string, want ...string) {
	t.Helper()
	if strings.Count(rows, "\x00")+1 != len(want) {
		t.Errorf("expected %d choices in %q", len(want), rows)
	}
	checkContains(t, rows, want...)
}

func TestTmuxPanesByScope(t *testing.T) {
	m := setupTmux(t)
	newGitRepo(t, "shop", "trunk")
	newGitRepo(t, "shop/nested", "main")
	gitRun(t, "-C", "shop", "worktree", "add", "-qb", "feat/login", "../feature")
	gitRun(t, "-C", "shop", "worktree", "add", "-q", "--detach", "../review")
	gitRun(t, "-C", "shop/nested", "worktree", "add", "-q", "--detach", "../../linked")
	mkdir(t, "feature/src/auth")
	m.session("main", m.home+"/shop")
	for _, path := range []string{"/feature/src/auth", "/review", "/linked"} {
		m.cmd("new-window", "-d", "-t", "main", "-c", m.home+path, "sleep", "90")
		m.waitFor(m.home+path, "list-panes", "-a", "-F", "#{pane_current_path}")
	}
	m.session("nested", m.home+"/shop/nested")
	m.tagged("renamed", m.home+"/linked")
	m.session("scratch", m.home)
	t.Chdir("feature")
	checkCandidates(t, m.choices("go", "-e", "nested"), "nested")
	checkCandidates(t, m.choices("-e", "--worktree"), "nested", "renamed")
	rows := m.choices("--panes", "--elsewhere")
	checkCandidates(t, rows, "nested:", "main:")
	checkContains(t, rows, "nested", "(detached)")
	checkEqual(t, m.choices("go", "--panes", "--elsewhere", "--worktree"), rows)
	rows = m.choices("go", "--panes", "--here", "login")
	checkCandidates(t, rows, "feat/login", "(detached)", "trunk")
	checkContains(t, rows, "src/auth")
	checkContains(t, readFile(t, m.home+"/args"), "login")
	m.selectRow(rows, "ctrl-y", "feat/login")
	runCLI(t, 0, "", "t", "go", "--panes", "--here", "login")
	checkEqual(t, readFile(t, m.home+"/clipboard"), m.home+"/feature/src/auth")
	checkEqual(t, m.cmd("list-clients"), "")
}

func TestTmuxPaneListAndCopy(t *testing.T) {
	m := setupTmux(t)
	gitRun(t, "init", "-qb", "feat/login", "shop app")
	mkdir(t, "shop app/sub")
	literal := m.home + "/Lee's app; touch ran"
	mkdir(t, literal)
	m.session("work", m.home+"/shop app/sub")
	m.session("scratch", literal)
	m.cmd("rename-window", "-t", "work", "editor")
	m.cmd("rename-window", "-t", "scratch", "outside")
	got := runCLI(t, 0, "", "tmux", "list", "--panes").out
	checkContains(t, strings.Join(strings.Fields(got), " "), "REPO BRANCH COMMAND LOCATION WINDOW DIR",
		"shop app feat/login sleep work:0.0 editor sub", "- - sleep scratch:0.0 outside "+literal)
	m.selectRow(m.choices("--panes"), "ctrl-y", literal)
	runCLI(t, 0, "", "t", "go", "--panes")
	checkEqual(t, readFile(t, "clipboard"), literal)
	header, _, _ := strings.Cut(got, "\n")
	checkContains(t, readFile(t, "args"), header, "ctrl-v:toggle-preview", "tmux capture-pane", "ctrl-y")
	checkAbsent(t, "ran")
	checkEqual(t, m.cmd("list-clients"), "")
}

func (m tmuxTest) targetPane() string {
	m.t.Helper()
	dir := m.home + "/destination"
	mkdir(m.t, dir)
	m.session("work", m.home)
	m.cmd("new-window", "-d", "-t", "work", "-n", "back", "sleep", "90")
	target := m.cmd("split-window", "-d", "-t", "work:back", "-c", dir, "-P", "-F", "#{pane_id}", "sleep", "90")
	m.waitFor(dir, "list-panes", "-a", "-F", "#{pane_current_path}")
	m.selectRow(m.choices("--panes"), "", dir)
	return target
}

func TestTmuxRejectsForgedSelections(t *testing.T) {
	m := setupTmux(t)
	target := m.targetPane()
	m.cmd("kill-pane", "-t", target)
	checkEqual(t, runCLI(t, 1, "", "t", "--panes").err, "Unexpected selection from fzf.\n")
	m.session("scratch", m.home)
	writeFile(t, "selection", "ctrl-y\x00forged\x00")
	for _, args := range [][]string{{"t"}, {"t", "--panes"}} {
		checkEqual(t, runCLI(t, 1, "", args...).err, "Unexpected selection from fzf.\n")
	}
	checkAbsent(t, "clipboard")
	checkEqual(t, m.cmd("list-clients"), "")
}

func TestTmuxJumpToInactivePane(t *testing.T) {
	m := setupTmux(t)
	m.client(m.targetPane(), "my", "t", "--panes")
}

func TestTmuxSwitchClient(t *testing.T) {
	for _, by := range []string{"session", "pane"} {
		t.Run(by, func(t *testing.T) {
			m := setupTmux(t)
			m.cmd("new-session", "-d", "-s", "source", "bash", "--noprofile", "--norc", "-i")
			m.client("source", "tmux", "attach-session", "-t", "source")
			t.Setenv("TMUX_PANE", m.cmd("display-message", "-pt", "source", "#{pane_id}"))
			var target, query string
			if by == "session" {
				newGitRepo(t, "shop", "main")
				m.tagged("work", m.home+"/shop")
				target = m.cmd("split-window", "-t", "work", "-P", "-F", "#{pane_id}", "cat")
				m.session("scratch", m.home)
				rows := m.choices()
				checkCandidates(t, rows, "scratch", "work")
				m.selectRow(rows, "", "work")
				query = "work"
			} else {
				target = m.targetPane()
				query = "--panes destination"
			}
			m.cmd("send-keys", "-t", "source", "my t go "+query, "Enter")
			m.waitClient(target)
			if strings.Contains(readFile(t, "candidates"), "source") {
				t.Fatal("included calling pane")
			}
			if by == "session" {
				checkEqual(t, readFile(t, ".config/my/session"), m.home+"/shop\n")
			}
		})
	}
}
