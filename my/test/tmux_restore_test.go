package cli_test

import (
	"testing"
)

func TestTmuxRestore(t *testing.T) {
	m := setupTmuxShop(t)
	t.Chdir("shop")
	gitRun(t, "worktree", "add", "-qb", "feat/login", "../login screen")
	m.client("shop", "my", "t", "add", ".")
	m.cmd("detach-client", "-s", "shop")
	m.client("shop@feat/login", "my", "t", "add", "feat/login")
	checkEqual(t, m.savedNames(), "shop\nshop@feat/login")
	m.cmd("send-keys", "-t", "shop@feat/login:", `"$HOME/bin/my" t go`, "Enter")
	m.waitClient("shop")
	m.cmd("kill-server")
	checkEqual(t, m.saved()["shop@feat/login"].Path, m.home+"/login screen")
	gitRun(t, "worktree", "add", "-qb", "unused", "../unused")
	t.Chdir(m.home)
	m.client("shop", "my", "t", "restore")
	checkEqual(t, m.cmd("list-sessions", "-F", "#{session_name}"), "shop\nshop@feat/login")
	checkEqual(t, m.worktree("shop@feat/login"), m.home+"/login screen")
	checkAbsent(t, "args")
}

func TestTmuxRestoreMissingOrRenamed(t *testing.T) {
	m := setupTmuxShop(t)
	gitRun(t, "-C", "shop", "worktree", "add", "-qb", "feat/login", "../login screen")
	login := m.home + "/login screen"
	m.writeSaved(map[string]savedSession{
		"gone":  {Path: m.home + "/gone", Worktree: true, Used: 30},
		"login": {Path: login, Worktree: true, Used: 20},
		"shop":  {Path: m.home + "/shop", Worktree: true, Used: 10},
	})
	m.tagged("review", login)
	m.session("shop", m.home)
	m.client("review", "my", "t", "restore")
	checkEqual(t, m.cmd("list-sessions", "-F", "#{session_name}"), "review\nshop\nshop-2")
	checkEqual(t, m.worktree("shop-2"), m.home+"/shop")
	checkAbsent(t, "args", "gone")
}
