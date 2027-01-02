package cli_test

import (
	"bufio"
	"context"
	"io"
	"strings"
	"testing"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

func TestTmuxRemove(t *testing.T) {
	m := setupTmuxShop(t)
	writeFile(t, "shop/notes", "draft")
	m.session("live", m.home)
	m.client("live", "tmux", "attach-session", "-t", "live")
	checkEqual(t, runCLI(t, 0, "", "t", "rm").err, "No detached sessions.\n")
	checkAbsent(t, "args")
	gitRun(t, "-C", "shop", "worktree", "add", "-qb", "feature", "../login")
	m.writeSaved(map[string]savedSession{
		"shop":         {Path: m.home + "/shop", Worktree: true},
		"shop@feature": {Path: m.home + "/login", Worktree: true},
		"review two":   {Path: m.home},
	})
	saved := readFile(t, savedFile)
	m.session("spare", m.home)
	m.tagged("review-one", m.home+"/shop")
	m.session("review two", m.home)
	rows := m.choices("rm", "review")
	checkCandidates(t, rows, "spare", "review-one", "review two")
	checkContains(t, readFile(t, "args"), "review", "--multi", "Tab: select multiple",
		"ctrl-v:toggle-preview", "tmux capture-pane")
	stub(t, "fzf", `tr '\000' '\n' | grep -F review | tr '\n' '\000'`)
	preview := runCLI(t, 0, "n\n", "t", "rm").err
	checkContains(t, preview, "review-one", "review two", "[y/N]")
	if strings.Contains(preview, "spare") {
		t.Fatal(preview)
	}
	checkEqual(t, readFile(t, savedFile), saved)
	runCLI(t, 0, "y\n", "t", "rm")
	checkEqual(t, m.cmd("list-sessions", "-F", "#{session_name}"), "live\nspare")
	checkEqual(t, m.savedNames(), "shop@feature")
	checkEqual(t, readFile(t, "shop/notes"), "draft")
	checkEqual(t, gitRun(t, "-C", "shop", "branch", "--show-current"), "main")
	m.client("shop@feature", "my", "t", "restore")
}

func TestTmuxCloseFromSessionPicker(t *testing.T) {
	m := setupTmux(t)
	m.writeSaved(map[string]savedSession{"doomed": {Path: m.home}})
	m.session("doomed", m.home)
	m.session("spare", m.home)
	m.selectRow(m.choices(), "ctrl-x", "doomed")
	checkContains(t, readFile(t, "args"), "Ctrl-X: close", "ctrl-x,ctrl-y")
	checkContains(t, runCLI(t, 0, "n\n", "t").err, "doomed", "[y/N]")
	m.cmd("has-session", "-t", "doomed")
	runCLI(t, 0, "y\n", "t")
	checkEqual(t, m.cmd("list-sessions", "-F", "#{session_name}"), "spare")
	checkEqual(t, m.savedNames(), "")
}

func confirmTmuxClose(t *testing.T, action string, status int, beforeConfirm func()) string {
	t.Helper()
	stub(t, "fzf", "cat")
	ctx, cancel := context.WithTimeout(t.Context(), 10*time.Second)
	defer cancel()
	cmd := myCommand(ctx, "t", action)
	input, err := cmd.StdinPipe()
	if err != nil {
		t.Fatal(err)
	}
	output, err := cmd.StderrPipe()
	if err != nil {
		t.Fatal(err)
	}
	if startErr := cmd.Start(); startErr != nil {
		t.Fatal(startErr)
	}
	log := bufio.NewReader(output)
	prompt, err := log.ReadString('?')
	if err != nil {
		t.Fatalf("waiting for confirmation: %q, %v", prompt, err)
	}
	beforeConfirm()
	if _, writeErr := io.WriteString(input, "y\n"); writeErr != nil {
		t.Fatal(writeErr)
	}
	rest, err := io.ReadAll(log)
	if err != nil {
		t.Fatal(err)
	}
	if waitErr := cmd.Wait(); cmd.ProcessState.ExitCode() != status {
		t.Fatalf("my t %s: %v, want exit %d, got %s", action, waitErr, status, rest)
	}
	return string(rest)
}

func TestTmuxRemoveRejectsForgedAndAttached(t *testing.T) {
	m := setupTmux(t)
	m.session("keep", m.home)
	id := m.cmd("display-message", "-pt", "keep", "#{session_id}")
	writeFile(t, "selection", id+"\tforged\x00")
	checkEqual(t, runCLI(t, 1, "y\n", "t", "rm").err, "Unexpected selection from fzf.\n")
	got := confirmTmuxClose(t, "rm", 1, func() {
		m.client("keep", "tmux", "attach-session", "-t", "keep")
	})
	checkContains(t, got, "[y/N]", `skipped "keep"`)
	m.waitClient("keep")
}

func TestTmuxPurge(t *testing.T) {
	m := setupTmuxShop(t)
	gitRun(t, "-C", "shop", "worktree", "add", "-qb", "topic", "../linked")
	writeFile(t, "shop/notes", "draft")
	m.writeSaved(map[string]savedSession{"other": {Path: m.home + "/other"}})
	m.session("live", m.home)
	m.client("live", "tmux", "attach-session", "-t", "live")
	m.tagged("shop review", m.home+"/shop")
	m.tagged("topic", m.home+"/linked")
	preview := runCLI(t, 0, "n\n", "tmux", "purge").err
	checkContains(t, strings.Join(strings.Fields(preview), " "), "live attached", "shop review detached", "topic detached",
		"disconnect clients", "stop their processes")
	if strings.Count(preview, "[y/N]") != 1 {
		t.Fatal(preview)
	}
	runCLI(t, 0, "", "t", "purge")
	for _, extra := range []string{"--yes", "-y", "extra"} {
		runCLI(t, 2, "y\n", "t", "purge", extra)
	}
	checkEqual(t, m.cmd("list-sessions", "-F", "#{session_name}"), "live\nshop review\ntopic")
	runCLI(t, 0, "y\n", "t", "purge")
	runCmd(t, 1, "", "tmux", "has-session")
	checkAbsent(t, "args")
	checkEqual(t, readFile(t, "shop/notes"), "draft")
	checkEqual(t, gitRun(t, "-C", "linked", "branch", "--show-current"), "topic")
	checkEqual(t, m.savedNames(), "live\nother\nshop review\ntopic")
	m.client("live", "my", "t", "restore")
}

func TestTmuxPurgeCallerLast(t *testing.T) {
	m := setupTmux(t)
	m.cmd("new-session", "-d", "-s", "caller", "bash", "--noprofile", "--norc", "-i")
	m.session("other", m.home)
	m.client("caller", "tmux", "attach-session", "-t", "caller")
	m.cmd("send-keys", "-t", "caller", "my t purge <<<y 2>prompt", "Enter")
	const deadline, interval = 5 * time.Second, 25 * time.Millisecond
	for until := time.Now().Add(deadline); time.Now().Before(until); time.Sleep(interval) {
		if _, err := process.QuietOutput(t.Context(), "tmux", "has-session"); err != nil {
			checkContains(t, strings.Join(strings.Fields(readFile(t, "prompt")), " "), "* caller attached")
			return
		}
	}
	t.Fatal("tmux still has sessions")
}

func TestTmuxCloseAfterRestart(t *testing.T) {
	for _, action := range []string{"rm", "purge"} {
		t.Run(action, func(t *testing.T) {
			m := setupTmux(t)
			m.session("original", m.home)
			got := confirmTmuxClose(t, action, 1, func() {
				m.cmd("kill-server")
				m.session("replacement", m.home)
			})
			checkContains(t, got, `skipped "original"`)
			m.cmd("has-session", "-t", "replacement")
		})
	}
}

func TestTmuxPurgeSparesLateSession(t *testing.T) {
	m := setupTmux(t)
	m.session("original", m.home)
	confirmTmuxClose(t, "purge", 0, func() { m.session("late", m.home) })
	checkEqual(t, m.cmd("list-sessions", "-F", "#{session_name}"), "late")
}
