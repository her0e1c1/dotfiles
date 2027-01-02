package cli_test

import (
	"encoding/json"
	"strings"
	"testing"
)

func TestInfoSummary(t *testing.T) {
	setupEnv(t)
	stub(t, "curl", "touch lookups; exit 1")
	t.Setenv("HTTPS_PROXY", "https://user:secret@example.invalid")
	t.Setenv("TMUX", "socket")
	t.Setenv("TMUX_PANE", "%2")
	stub(t, "tmux", `[[ $* == 'display-message -p -t %2 #{session_name}' ]] && echo work`)
	result := runCLI(t, 0, "", "i")
	checkContains(t, result.out, "[system]", "[env]", "[ip]", "local_ip", "configured", "work", "desktop-linux")
	if strings.Contains(result.out+result.err, "secret") {
		t.Fatal("credential exposed")
	}
	data := runCLI(t, 0, "", "info", "--json").out
	checkContains(t, data, `"proxy":"configured"`, `"tmux":"work"`, `"local_ip":`)
	if !json.Valid([]byte(data)) || strings.Contains(data, "secret") {
		t.Fatal("unsafe or invalid JSON")
	}
	checkAbsent(t, "lookups")
	for _, old := range []string{"doctor", "dr", "env", "e", "ip"} {
		runCLI(t, 2, "", old)
	}
}

func TestInfoAll(t *testing.T) {
	home := setupCLI(t)
	_, status := checkLocalIP(t)
	t.Setenv("PATH", home+"/bin")
	stub(t, "curl", `if [[ $1 == --version ]]; then echo 'curl 1';exit;fi
echo "$*" >>lookups
echo '{"ip":"203.0.113.7","country":"JP"}'`)
	result := runCLI(t, status, "", "i", "--all", "--json")
	if !json.Valid([]byte(result.out)) {
		t.Fatal(result.out)
	}
	checkContains(t, result.out, `"system":`, `"env":`, `"git":`, `"tools":`, `"country":"JP"`, `"version":"curl 1"`)
	checkEqual(t, readFile(t, "lookups"), selfRequest)
	checkContains(t, runCLI(t, status, "", "i", "--all").out, "[git]", "[tools]", "Global:", "203.0.113.7")
}

func TestInfoDetails(t *testing.T) {
	home := setupCLI(t)
	gitRun(t, "init", "-qb", "topic")
	gitRun(t, "config", "user.email", "local@example.org")
	gitRun(t, "commit", "-qm", "first", "--allow-empty")
	checkContains(t, runCLI(t, 0, "", "i", "git", "--json").out,
		`"branch":"topic"`, `"changes":"1"`, "first", "local@example.org")
	checkContains(t, runCLI(t, 0, "", "info", "system").out, "arch", "memory", "disk_free")
	stub(t, "go", `[[ $1 == version ]] && echo 'go version test'`)
	stub(t, "tmux", `[[ $1 == -V ]] && echo "tmux test"`)
	stub(t, "ssh", `echo 'OpenSSH test' >&2`)
	checkContains(t, runCLI(t, 0, "", "i", "tools", "go", "ssh", "tmux", "--json").out,
		home+"/bin/go", "go version test", "OpenSSH test", "tmux test")
	stub(t, "unknown", "touch ran")
	runCLI(t, 2, "", "i", "tools", "unknown")
	runCLI(t, 2, "", "i", "tools", "git", "unknown")
	checkAbsent(t, "ran")
}

func TestInfoGitIgnoresDisplayConfig(t *testing.T) {
	home := setupCLI(t)
	stub(t, "gpg", `if [[ $* == *-bsau* ]]; then
printf '\n[GNUPG:] SIG_CREATED \n' >&2
printf -- '-----BEGIN PGP SIGNATURE-----\n\nfake\n-----END PGP SIGNATURE-----\n'
else echo 'gpg: Good signature' >&2; fi`)
	gitRun(t, "init", "-qb", "topic")
	gitRun(t, "config", "gpg.program", home+"/bin/gpg")
	gitRun(t, "commit", "-qS", "-m", "first", "--allow-empty")
	gitRun(t, "config", "log.showSignature", "true")
	gitRun(t, "config", "status.showUntrackedFiles", "no")
	commit := gitRun(t, "log", "-1", "--no-show-signature", "--format=%h")
	checkContains(t, runCLI(t, 0, "", "i", "git", "--json").out, `"changes":"1"`, `"commit":"`+commit+` first"`)
}

func TestInfoToolsPrefersStdout(t *testing.T) {
	setupCLI(t)
	stub(t, "docker", `echo 'WARNING: Error loading config file' >&2
echo 'Docker version test'`)
	checkContains(t, runCLI(t, 0, "", "i", "tools", "docker", "--json").out, `"version":"Docker version test"`)
}
