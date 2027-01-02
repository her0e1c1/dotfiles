package cli_test

import "testing"

func setupEnv(t *testing.T) string {
	t.Helper()
	home := setupCLI(t)
	for _, key := range []string{"HTTP_PROXY", "HTTPS_PROXY", "ALL_PROXY", "http_proxy", "https_proxy", "all_proxy"} {
		t.Setenv(key, "")
	}
	t.Setenv("SHELL", "/bin/bash")
	t.Setenv("DOCKER_CONTEXT", "")
	t.Setenv("DOCKER_HOST", "")
	t.Setenv("configs", `[{"path":"/work tree/mise.toml","tools":["secret"]},{"path":"/global.toml"}]`)
	for tool, reply := range map[string]string{
		"mise": `echo "$configs"`,
		"docker": `if read -r line; then echo "consumed input" >>"$HOME/calls"; fi
echo secret >&2
echo "${DOCKER_CONTEXT:-desktop-linux}"`,
	} {
		stub(t, tool, `echo "${0##*/} $*" >>"$HOME/calls"
[[ -z $unavailable ]] || exit 1
`+reply)
	}
	return home
}

func TestEnvReport(t *testing.T) {
	home := setupEnv(t)
	checkContains(t, runCLI(t, 2, "", "info", "env", "extra").err, `unknown command "extra" for "my info env"`)
	checkAbsent(t, "calls")
	gitRun(t, "init", "-q", "-b", "feature", "work tree")
	t.Chdir("work tree")
	gitRun(t, "remote", "add", "origin", "https://user:secret@example.invalid/project")
	mkdir(t, "nested")
	t.Chdir("nested")
	report := runCLI(t, 0, "keep this input\n", "info", "env")
	checkEqual(t, report.err, "")
	checkEqual(t, report.out, "mise     /work tree/mise.toml, /global.toml\nGit      "+home+`/work tree (feature)
Docker   desktop-linux
tmux     none
Proxy    none
Shell    /bin/bash
`)
	checkEqual(t, readFile(t, home+"/calls"), "mise config ls --json\ndocker context show\n")
}

func TestEnvStreaming(t *testing.T) {
	setupEnv(t)
	stub(t, "docker", "cat rows >early; echo desktop-linux")
	runCmd(t, 0, "", "sh", "-c", "my info env >rows")
	checkEqual(t, readFile(t, "early"), "mise     /work tree/mise.toml, /global.toml\nGit      no worktree\n")
}

func TestEnvDetached(t *testing.T) {
	home := setupEnv(t)
	gitRun(t, "init", "-qb", "main")
	gitRun(t, "commit", "-qm", "initial", "--allow-empty")
	gitRun(t, "switch", "-q", "--detach")
	checkContains(t, runCLI(t, 0, "", "info", "env").out,
		"Git      "+home+" (detached "+gitRun(t, "rev-parse", "--short", "HEAD")+")")
}

func TestEnvOverrides(t *testing.T) {
	setupEnv(t)
	t.Setenv("DOCKER_HOST", "ssh://user:secret@example.invalid")
	checkEqual(t, runCLI(t, 0, "", "info", "env").out, `mise     /work tree/mise.toml, /global.toml
Git      no worktree
Docker   DOCKER_HOST override
tmux     none
Proxy    none
Shell    /bin/bash
`)
	t.Setenv("DOCKER_CONTEXT", "remote")
	checkContains(t, runCLI(t, 0, "", "info", "env").out, "Docker   remote\n")
	checkEqual(t, readFile(t, "calls"), "mise config ls --json\nmise config ls --json\ndocker context show\n")
}

func TestEnvUnavailable(t *testing.T) {
	setupEnv(t)
	t.Setenv("configs", "[]")
	checkContains(t, runCLI(t, 0, "", "info", "env").out, "mise     none\n")
	t.Setenv("configs", "secret")
	checkContains(t, runCLI(t, 0, "", "info", "env").out, "mise     unavailable\n")
	t.Setenv("unavailable", "1")
	checkContains(t, runCLI(t, 0, "", "info", "env").out, "mise     unavailable", "Docker   unavailable")
}
