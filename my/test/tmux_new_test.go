package cli_test

import "testing"

func setupTmuxShop(t *testing.T) tmuxTest {
	t.Helper()
	m := setupTmux(t)
	newGitRepo(t, "shop", "main")
	return m
}

func (m tmuxTest) worktree(name string) string {
	m.t.Helper()
	return m.cmd("show-options", "-qvt", "="+name+":", "@my_worktree")
}

func TestTmuxNewReuse(t *testing.T) {
	m := setupTmuxShop(t)
	mkdir(t, "shop/src")
	t.Chdir("shop/src")
	m.client("shop", "my", "t", ".")
	checkEqual(t, m.worktree("shop"), m.home+"/shop")
	m.waitFor(m.home+"/shop", "display-message", "-pt", "shop", "#{pane_current_path}")
	m.cmd("rename-session", "-t", "shop", "review")
	m.cmd("new-window", "-t", "review", "-c", m.home, "sleep", "90")
	m.cmd("detach-client", "-s", "review")
	m.client("review", "my", "t", ".")
	checkEqual(t, m.cmd("list-sessions", "-F", "#{session_name} #{session_windows}"), "review 2")
	checkContains(t, runCLI(t, 1, "", "t", "new").err, "my tmux go")
	checkAbsent(t, m.home+"/args")
}

func TestTmuxNewFromSession(t *testing.T) {
	m := setupTmuxShop(t)
	m.cmd("new-session", "-d", "-s", "source", "-n", "shop-dev", "-c", m.home+"/shop",
		"bash", "--noprofile", "--norc", "-i")
	m.cmd("set-option", "-t", "source:", "@my_worktree", m.home+"/docs")
	m.client("source", "tmux", "attach-session", "-t", "source")
	m.cmd("send-keys", "-t", "source:", "my t .", "Enter")
	m.waitClient("shop")
	checkEqual(t, m.worktree("shop"), m.home+"/shop")
	checkEqual(t, m.worktree("source"), m.home+"/docs")
}

func TestTmuxNewLiteralPath(t *testing.T) {
	m := setupTmux(t)
	m.session("shop", m.home)
	dir := m.home + "/Lee's 5% #} #{session_name}/shop;"
	newGitRepo(t, dir, "main")
	t.Chdir(dir)
	m.client("shop-2", "my", "t", ".")
	checkEqual(t, m.worktree("shop-2"), dir)
	m.waitFor(dir, "display-message", "-pt", "shop-2", "#{pane_current_path}")
	checkEqual(t, m.cmd("display-message", "-pt", "shop-2", "#{session_path}"), dir)
	checkEqual(t, m.worktree("shop"), "")
}

func TestTmuxNewLinked(t *testing.T) {
	m := setupTmuxShop(t)
	gitRun(t, "-C", "shop", "worktree", "add", "-qb", "parent", "../other")
	t.Chdir("other")
	gitRun(t, "commit", "-qm", "second", "--allow-empty")
	m.client("shop@feat/login", "my", "t", "feat/login")
	dir := m.home + "/shop/.worktrees/feat/login"
	checkEqual(t, m.worktree("shop@feat/login"), dir)
	checkEqual(t, gitRun(t, "-C", dir, "branch", "--show-current"), "feat/login")
	checkEqual(t, gitRun(t, "-C", dir, "rev-parse", "HEAD"), gitRun(t, "rev-parse", "parent"))
	checkEqual(t, gitRun(t, "config", "branch.feat/login.base"), "parent")
	checkAbsent(t, m.home+"/args")
}

func TestTmuxNewCheckoutLocation(t *testing.T) {
	m := setupTmuxShop(t)
	t.Chdir("shop")
	gitRun(t, "worktree", "add", "-q", "--detach", "../pr-42")
	gitRun(t, "worktree", "add", "-qb", "feat/login", "../custom path")
	m.client("shop@feat/login", "my", "t", "feat/login")
	checkEqual(t, m.worktree("shop@feat/login"), m.home+"/custom path")
	m.cmd("rename-session", "-t", "shop@feat/login", "renamed")
	m.cmd("detach-client", "-s", "renamed")
	m.client("renamed", "my", "t", "feat/login")
	m.cmd("detach-client", "-s", "renamed")
	checkAbsent(t, ".worktrees", m.home+"/args")
	t.Chdir("../pr-42")
	m.client("shop@pr-42", "my", "t", ".")
	checkEqual(t, m.worktree("shop@pr-42"), m.home+"/pr-42")
}

func TestTmuxNewOccupiedBranches(t *testing.T) {
	m := setupTmuxShop(t)
	t.Chdir("shop")
	gitRun(t, "worktree", "add", "-qb", "feat/login", "../custom path")
	gitRun(t, "worktree", "add", "-qb", "docs", "../docs")
	gitRun(t, "branch", "local")
	gitRun(t, "update-ref", "refs/remotes/origin/feat/login", "HEAD")
	gitRun(t, "update-ref", "refs/remotes/origin/remote-only", "HEAD")
	m.tagged("renamed", m.home+"/custom path")
	m.session("shop@docs", m.home+"/docs")
	m.tagged("current", m.home+"/shop")
	checkCandidates(t, m.choices("new"), "refs/heads/docs", "refs/heads/local", "refs/remotes/origin/remote-only")
	m.cmd("kill-session", "-t", "renamed")
	checkContains(t, m.choices("new"), "refs/heads/feat/login\t")
}

func TestTmuxNewElsewhere(t *testing.T) {
	m := setupTmuxShop(t)
	newGitRepo(t, "docs", "main")
	newGitRepo(t, "busy", "main")
	gitRun(t, "-C", "shop", "worktree", "add", "-qb", "feature", "../feature")
	gitRun(t, "-C", "docs", "worktree", "add", "-qb", "review", "../review")
	mkdir(t, "feature/src")
	writeFile(t, ".config/my/dirs", m.home+"/feature/src\n"+m.home+"/review\n"+m.home+"/shop\n"+m.home+"/busy\n")
	m.tagged("review", m.home+"/review")
	m.tagged("busy", m.home+"/busy")
	for _, args := range [][]string{{"new"}, {"new", "-e"}} {
		checkEqual(t, m.choices(args...), m.home+"/shop\n"+m.home+"/docs\n")
	}
	checkContains(t, readFile(t, "args"), "Repository > ")
	for _, dir := range []string{"/shop", "/feature/src"} {
		t.Chdir(m.home + dir)
		checkEqual(t, m.choices("new", "--elsewhere"), m.home+"/docs\n")
	}
	writeFile(t, m.home+"/selection", m.home+"/docs\n")
	m.client("docs", "my", "t", "new", "-e")
	checkEqual(t, m.worktree("docs"), m.home+"/docs")
	movePath(t, m.home+"/args", m.home+"/first-args")
	checkContains(t, runCLI(t, 1, "", "t", "new", "-e").err, "my tmux go")
	checkAbsent(t, m.home+"/args")
}

func TestTmuxNewAll(t *testing.T) {
	m := setupTmuxShop(t)
	newGitRepo(t, "docs", "main")
	writeFile(t, ".config/my/dirs", m.home+"/shop\n"+m.home+"/docs\n")
	t.Chdir("shop")
	gitRun(t, "worktree", "add", "-qb", "feat/login", "../custom path")
	m.tagged("renamed", m.home+"/custom path")
	m.tagged("shop", m.home+"/shop")
	m.tagged("docs", m.home+"/docs")
	checkContains(t, runCLI(t, 1, "", "t", "new").err, "all branches have sessions")
	rows := m.choices("new", "--all")
	checkCandidates(t, rows, "refs/heads/main\t", "refs/heads/feat/login\t")
	checkEqual(t, m.choices("new", "--all", "-e"), m.home+"/docs\n")
	m.selectRow(rows, "", "refs/heads/feat/login")
	m.client("renamed", "my", "t", "new", "--all")
	m.cmd("detach-client", "-s", "renamed")
	m.client("shop", "my", "t", "new", "--all", ".")
	m.client("renamed", "my", "t", "new", "--all", "feat/login")
	writeFile(t, m.home+"/selection", m.home+"/docs\n")
	m.client("docs", "my", "t", "new", "--all", "-e")
	checkEqual(t, m.cmd("list-sessions", "-F", "#{session_name}"), "docs\nrenamed\nshop")
	checkAbsent(t, ".worktrees")
}

func TestTmuxNewNoMain(t *testing.T) {
	m := setupTmuxShop(t)
	gitRun(t, "clone", "-q", "--bare", "shop", "archive.git")
	gitRun(t, "-C", "archive.git", "worktree", "add", "-q", "../archive-review", "main")
	writeFile(t, ".config/my/dirs", m.home+"/shop\n"+m.home+"/archive-review\n")
	t.Chdir("shop")
	checkContains(t, runCLI(t, 1, "", "t", "new", "--elsewhere").err, "no other visited repositories")
	checkAbsent(t, m.home+"/args")
	runCmd(t, 1, "", "tmux", "has-session")
}

func TestTmuxNewRemote(t *testing.T) {
	m := setupTmuxShop(t)
	t.Chdir("shop")
	originRef(t, "main")
	gitRun(t, "remote", "add", "team", "../not-fetched")
	for _, remote := range []string{"origin", "team"} {
		gitRun(t, "update-ref", "refs/remotes/"+remote+"/feat/login", "HEAD")
	}
	rows := m.choices("new")
	checkCandidates(t, rows, "refs/heads/main\t[local]\tmain",
		"refs/remotes/origin/feat/login", "refs/remotes/team/feat/login")
	m.selectRow(rows, "", "refs/remotes/team/feat/login")
	m.client("shop@feat/login", "my", "t", "new")
	checkEqual(t, gitRun(t, "-C", ".worktrees/feat/login", "rev-parse", "--abbrev-ref", "@{upstream}"), "team/feat/login")
	runCmd(t, 1, "", "git", "config", "branch.feat/login.base")
}

func TestTmuxNewExplicitTracking(t *testing.T) {
	m := setupTmuxShop(t)
	t.Chdir("shop")
	for _, remote := range []string{"team", "fork"} {
		gitRun(t, "remote", "add", remote, "../not-fetched")
		gitRun(t, "update-ref", "refs/remotes/"+remote+"/topic", "HEAD")
	}
	checkContains(t, runCLI(t, 1, "", "t", "new", "topic").err, "multiple remotes")
	checkAbsent(t, ".worktrees")
	gitRun(t, "switch", "-qc", "topic", "--track", "team/topic")
	gitRun(t, "commit", "-qm", "second", "--allow-empty")
	tip := gitRun(t, "rev-parse", "HEAD")
	gitRun(t, "switch", "-q", "main")
	m.client("shop@topic", "my", "t", "team/topic")
	checkEqual(t, gitRun(t, "-C", ".worktrees/topic", "rev-parse", "HEAD"), tip)
	checkEqual(t, gitRun(t, "-C", ".worktrees/topic", "rev-parse", "--abbrev-ref", "@{upstream}"), "team/topic")
	runCmd(t, 1, "", "git", "config", "branch.topic.base")
	checkEqual(t, runCLI(t, 1, "", "t", "new", "fork/topic").err,
		"my tmux: local \"topic\" does not track fork/topic\n")
}

func TestTmuxNewLocalFirst(t *testing.T) {
	m := setupTmuxShop(t)
	t.Chdir("shop")
	gitRun(t, "branch", "topic")
	gitRun(t, "commit", "-qm", "second", "--allow-empty")
	originRef(t, "topic")
	m.client("shop@topic", "my", "t", "topic")
	checkEqual(t, gitRun(t, "-C", ".worktrees/topic", "rev-parse", "HEAD"), gitRun(t, "rev-parse", "HEAD^"))
	runCmd(t, 1, "", "git", "config", "branch.topic.remote")
	runCmd(t, 1, "", "git", "config", "branch.topic.base")
}

func TestTmuxNewDoesNotStart(t *testing.T) {
	m := setupTmuxShop(t)
	t.Chdir("shop")
	m.selectRow(m.choices("new"), "ctrl-y", "main")
	runCLI(t, 0, "", "tmux", "new")
	checkEqual(t, readFile(t, m.home+"/clipboard"), "main")
	writeFile(t, m.home+"/selection", "\x00new\t"+m.home+"\x00")
	checkEqual(t, runCLI(t, 1, "", "t", "new").err, "Unexpected selection from fzf.\n")
	for _, branch := range []string{"../bad", "/main"} {
		checkEqual(t, runCLI(t, 1, "", "t", "new", branch).err,
			"my worktree: invalid branch name \""+branch+"\"\n")
	}
	runCLI(t, 2, "", "t", "new", "one", "two")
	checkAbsent(t, ".worktrees")
	gitRun(t, "worktree", "add", "-qb", "unrelated", ".worktrees/topic")
	checkEqual(t, runCLI(t, 1, "", "t", "new", "topic").err,
		"my tmux: worktree path unavailable or already in use: "+m.home+"/shop/.worktrees/topic\n")
	checkEqual(t, gitRun(t, "-C", ".worktrees/topic", "branch", "--show-current"), "unrelated")
	runCmd(t, 1, "", "git", "show-ref", "--verify", "--quiet", "refs/heads/topic")
	runCmd(t, 1, "", "tmux", "has-session")
}

func TestTmuxNewMissingWorktree(t *testing.T) {
	m := setupTmuxShop(t)
	t.Chdir("shop")
	gitRun(t, "worktree", "add", "-qb", "topic", "../linked")
	movePath(t, "../linked", "../moved")
	checkEqual(t, runCLI(t, 1, "", "t", "new", "topic").err,
		"my tmux: unavailable worktree \""+m.home+"/linked\"\n")
	checkAbsent(t, ".worktrees")
}

func TestTmuxNewGitFailure(t *testing.T) {
	setupTmuxShop(t)
	t.Chdir("shop")
	wrapGit(t, `if [[ $1 == worktree && $2 == add ]]; then
  echo "cannot create checkout" >&2
  exit 43
fi
exec "$REAL_GIT" "$@"`)
	checkEqual(t, runCLI(t, 43, "", "t", "new", "topic").err, "cannot create checkout\n")
}

func TestTmuxNewChangesDuringPick(t *testing.T) {
	for _, tc := range []struct{ name, change, path string }{
		{"shop@main", "git switch -qc other; git worktree add -q ../moved main", "/moved"},
		{"review", `tmux new-session -d -s review sleep 90; tmux set-option -t review @my_worktree "$HOME/shop"`, "/shop"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			m := setupTmuxShop(t)
			t.Chdir("shop")
			stub(t, "fzf", `set -e; row=$(cat); `+tc.change+`; printf '\0%s\0' "$row"`)
			if tc.name == "review" {
				checkContains(t, runCLI(t, 1, "", "t", "new").err, "already exists")
			} else {
				m.client(tc.name, "my", "t", "new")
			}
			checkEqual(t, m.worktree(tc.name), m.home+tc.path)
			checkEqual(t, m.cmd("list-sessions", "-F", "#{session_name}"), tc.name)
		})
	}
}

func TestTmuxNewDetached(t *testing.T) {
	m := setupTmuxShop(t)
	t.Chdir("shop")
	checkContains(t, runCLI(t, 1, "", "t", "go").err, "no other sessions")
	checkContains(t, runCLI(t, 1, "", "t", "--all").err, "no other sessions")
	runCmd(t, 1, "", "tmux", "has-session")
	m.client("shop", "my", "t", "new", ".")
	checkContains(t, runCLI(t, 1, "", "t", "new", ".").err, "already exists")
	m.cmd("send-keys", "-t", "shop:", "my t new feat/login", "Enter")
	m.waitClient("shop@feat/login")
	checkEqual(t, m.worktree("shop@feat/login"), m.home+"/shop/.worktrees/feat/login")
	checkContains(t, runCLI(t, 1, "", "t", "new", "feat/login").err, "already exists")
}

func TestTmuxBranchNamedLikeCommand(t *testing.T) {
	m := setupTmuxShop(t)
	t.Chdir("shop")
	m.client("shop@go", "my", "t", "--", "go")
	checkEqual(t, m.worktree("shop@go"), m.home+"/shop/.worktrees/go")
}
