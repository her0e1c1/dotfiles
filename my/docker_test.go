package main

import (
	"os"
	"strings"
	"testing"
	"time"
)

const (
	webID   = "0000000000000000000000000000000000000000000000000000000000000011"
	labID   = "0000000000000000000000000000000000000000000000000000000000000017"
	webLogs = "logs\n--tail\n100\n--follow\n" + webID + "\n"
)

func setupDocker(t *testing.T) string {
	t.Helper()
	project := setupCLI(t) + "/Lee's project"
	mkdir(t, project)
	t.Setenv("web", webID)
	t.Setenv("lab", labID)
	writeFile(t, "running", `{"id":"`+webID+`","name":"/work-web-1","project":"acme","service":"api",`+
		`"directory":"`+project+`","state":"running","health":"healthy","image":"shop/api:latest",`+
		`"started":"2025-02-03T14:00:00Z",`+
		`"mounts":[{"Type":"bind","Source":"/src","Destination":"/app","RW":false}],`+
		`"ports":{"8080/tcp":[{"HostIp":"0.0.0.0","HostPort":"3000"}],`+
		`"9090/tcp":[{"HostIp":"127.0.0.1","HostPort":"4000"}],`+
		`"92/tcp":[{"HostIp":"192.0.2.1","HostPort":"8092"}],`+
		`"53/udp":[{"HostIp":"0.0.0.0","HostPort":"5300"}]}}
{"id":"`+labID+`","name":"/lab-web","state":"running"}
`)
	writeFile(t, "stopped", `{"id":"worker-id","name":"/worker","state":"exited","exitCode":23,`+
		`"directory":"`+project+`/nested"}
{"id":"crash-id","name":"/broken","state":"restarting","exitCode":1}
`)
	stub(t, "docker", `cd "$HOME" || exit 99
case "$*" in
`+dockerContextCase+`
"ps --quiet --no-trunc --all"|"ps --quiet --no-trunc --filter status=running")
  [[ -n $empty ]] || printf '%s\n' "$web" "$lab"
  [[ $4 != --all ]] || printf '%s\n' worker-id crash-id
  exit "${list_status:-0}" ;;
"container inspect --format "*" $web $lab"*)
  cat running
  [[ $* != *" worker-id crash-id" ]] || cat stopped
  exit "${inspect_status:-0}" ;;
"exec "*|"logs "*|"restart "*|"stop "*|"rm "*)
  echo "$DOCKER_CLI_HINTS" >hints
  printf '%s\n' "$@" | tee invoked
  exit "${action_status:-0}" ;;
*) exit 99 ;;
esac`)
	stub(t, "fzf", `case "$*" in
*"Docker "*"> "*) step=container; match=${target:-$web}; echo "$key" ;;
*"Host → container"*) step=port; match=4000 ;;
*) step=action; match=${action:-logs} ;;
esac
printf '%s\n' "$@" >"$step.args"
cat >"$step.rows"
[[ $cancel != "$step" ]] || exit "${picker_status:-130}"
for id in "$match" $second; do
  grep "^$id" "$step.rows" || echo "$id"
done`)
	stub(t, "lsof", `[[ -n "$listener" ]] || exit 1
if [[ $* == *-Fn0 ]]; then printf 'n%s\0' "$listener"; else echo 123; fi`)
	stub(t, "ps", "echo node")
	stub(t, "wslview", `echo "wslview $*"`)
	stub(t, "pbcopy", `cat >"$HOME/clipboard"`)
	return project
}

func TestDockerPortActions(t *testing.T) {
	project := setupDocker(t)
	gitRun(t, "init", "-qb", "feat/login", project)
	checkEqual(t, runCLI(t, 0, "", "pt", "3000").out, webLogs)
	rows := readFile(t, "action.rows")
	checkContains(t, rows, "acme/api", "3000→8080", project, "feat/login")
	if strings.Contains(rows, "4000") {
		t.Fatal("included unrelated port")
	}
	checkMenu(t, "action.rows", "cd copy logs open shell")
	t.Setenv("action", "cd")
	checkEqual(t, runCLI(t, 0, "", "pt", "3000").out, project+"\n")
	t.Setenv("action", "shell")
	t.Setenv("action_status", "7")
	checkContains(t, runCLI(t, 7, "", "pt", "3000").out, webID+"\nsh\n")
	t.Setenv("action", "open")
	checkEqual(t, runCLI(t, 0, "", "pt", "4000").out, "wslview http://localhost:4000\n")
	checkAbsent(t, "port.rows")
}

func TestDockerPortAvailability(t *testing.T) {
	project := setupDocker(t)
	for _, port := range []string{"300", "8080", "8092", "5300"} {
		runCLI(t, 1, "", "pt", port)
	}
	t.Setenv("endpoint", "ssh://host")
	runCLI(t, 1, "", "pt", "3000")
	checkAbsent(t, "action.rows")
	t.Setenv("listener", project)
	t.Setenv("action", "open")
	runCLI(t, 0, "", "pt", "3000")
	checkMenu(t, "action.rows", "cd copy open")
	t.Setenv("endpoint", "")
	runCLI(t, 0, "", "pt", "3000")
	checkContains(t, readFile(t, "action.rows"), "PID 123", "acme/api")
	t.Setenv("list_status", "1")
	checkEqual(t, runCLI(t, 0, "", "pt", "3000").out, "wslview http://localhost:3000\n")
	checkMenu(t, "action.rows", "cd copy open")
}

func TestPortWithSlowDocker(t *testing.T) {
	project := setupDocker(t)
	t.Setenv("listener", project)
	t.Setenv("action", "open")
	stub(t, "docker", "sleep 10\necho unreachable")
	start := time.Now()
	checkEqual(t, runCLI(t, 0, "", "pt", "3000").out, "wslview http://localhost:3000\n")
	if elapsed := time.Since(start); elapsed >= 6*time.Second {
		t.Errorf("waited for wrapper's child for %s", elapsed)
	}
}

func TestDockerPicker(t *testing.T) {
	setupDocker(t)
	checkEqual(t, runCLI(t, 0, "", "docker").out, webLogs)
	checkContains(t, readFile(t, "container.rows"), webID+"\t", "acme/api", "3000", "work-web-1", labID+"\t", "lab-web")
	args := readFile(t, "container.args")
	checkContains(t, args, "--with-nth=2..", "hidden", "ctrl-v:toggle-preview", "Ctrl-V: logs",
		"docker logs --tail 30 {1} 2>&1", "--expect\nctrl-y\n", "--no-multi")
	if strings.Contains(args, "ctrl-p:") || strings.Contains(args, "Tab: select multiple") {
		t.Fatalf("unexpected bindings: %s", args)
	}
	checkMenu(t, "action.rows", "cd copy info logs open restart shell stop")
}

func TestDockerQuerySelection(t *testing.T) {
	setupDocker(t)
	t.Setenv("action_status", "9")
	checkEqual(t, runCLI(t, 9, "", "d", "logs", "AcM").out, webLogs)
	checkContains(t, runCLI(t, 9, "", "d", "LAB").out, labID)
	checkMenu(t, "action.rows", "info logs restart shell stop")
	checkAbsent(t, "container.rows")
	t.Setenv("target", labID)
	checkEqual(t, runCLI(t, 9, "", "docker", "shell", "web").out, "exec\n--detach-keys\nctrl-q,q\n-it\n"+labID+"\nsh\n")
	checkContains(t, readFile(t, "container.rows"), webID, labID)
}

func TestDockerCD(t *testing.T) {
	project := setupDocker(t)
	checkEqual(t, runCLI(t, 0, "", "docker", "cd", "API").out, project+"\n")
	checkEqual(t, runCmd(t, 0, "", "bash", "-ec", `eval "$(my init bash)"; my docker cd api; pwd`).out, project+"\n")
	checkAbsent(t, "container.rows")
	checkEqual(t, runCLI(t, 0, "", "docker", "cd").out, project+"\n")
	rows := readFile(t, "container.rows")
	if !strings.HasPrefix(rows, webID) || strings.Count(rows, "\n") != 1 {
		t.Fatalf("single candidate: %q", rows)
	}
	checkAbsent(t, "action.rows")
	checkContains(t, runCLI(t, 1, "", "d", "cd", "lab").err, "local Compose project directory")
	if err := os.Rename(project, project+"-missing"); err != nil {
		t.Fatal(err)
	}
	runCLI(t, 1, "", "d", "cd", "api")
}

func TestDockerOpenAndCopy(t *testing.T) {
	setupDocker(t)
	checkEqual(t, runCLI(t, 0, "", "d", "open", "3000").out, "wslview http://localhost:3000\n")
	t.Setenv("action", "open")
	checkEqual(t, runCLI(t, 0, "", "d", "4000").out, "wslview http://localhost:4000\n")
	runCLI(t, 0, "", "d", "copy", "3000")
	checkEqual(t, readFile(t, "clipboard"), "http://localhost:3000")
	checkAbsent(t, "port.rows", "container.rows")
	checkEqual(t, runCLI(t, 0, "", "d", "open", "api").out, "wslview http://localhost:4000\n")
	checkEqual(t, readFile(t, "port.rows"), "3000→8080\n4000→9090\n")
	t.Setenv("action", "copy")
	runCLI(t, 0, "", "d", "api")
	checkContains(t, runCLI(t, 1, "", "d", "open", "lab").err, "published TCP port")
	for _, port := range []string{"300", "8080", "5300", "8092"} {
		runCLI(t, 1, "", "d", "copy", port)
	}
	t.Setenv("endpoint", "ssh://host")
	runCLI(t, 1, "", "d", "copy", "api")
	checkEqual(t, readFile(t, "clipboard"), "http://localhost:4000")
}

func TestDockerLocalEndpoints(t *testing.T) {
	for _, endpoint := range []string{"tcp://localhost:2375", "tcp://127.0.0.1:2375", "tcp://[::1]:2375"} {
		if !(dockerTarget{endpoint: endpoint}).local() {
			t.Errorf("local endpoint %q rejected", endpoint)
		}
	}
	setupDocker(t)
	for _, endpoint := range []string{"tcp://192.0.2.1:2375", "tcp://[::1", "ssh://localhost"} {
		t.Setenv("endpoint", endpoint)
		res := runCLI(t, 1, "", "d", "open", "3000")
		checkEqual(t, res.err, "my docker: a local Docker connection is required\n")
		checkEqual(t, res.out, "")
	}
	runCLI(t, 0, "", "d", "acme")
	checkMenu(t, "action.rows", "info logs restart shell stop")
}

func TestDockerCancellation(t *testing.T) {
	setupDocker(t)
	t.Setenv("action", "open")
	for _, step := range []string{"container", "action", "port"} {
		t.Setenv("cancel", step)
		checkEqual(t, runCLI(t, 0, "", "d").out, "")
		if !exists(t, step+".rows") {
			t.Errorf("skipped %s picker", step)
		}
	}
	t.Setenv("cancel", "container")
	t.Setenv("picker_status", "1")
	checkEqual(t, runCLI(t, 0, "", "d", "shell").out, "")
	checkAbsent(t, "invoked")
}

func TestDockerListFailure(t *testing.T) {
	setupDocker(t)
	t.Setenv("empty", "1")
	runCLI(t, 0, "", "docker")
	runCLI(t, 1, "", "d", "shell", "api")
	t.Setenv("empty", "")
	runCLI(t, 1, "", "d", "logs", "missing")
	t.Setenv("list_status", "5")
	runCLI(t, 5, "", "d", "shell")
	t.Setenv("list_status", "")
	t.Setenv("inspect_status", "6")
	runCLI(t, 6, "", "d")
	checkAbsent(t, "container.rows", "action.rows", "invoked")
}

func TestDockerHere(t *testing.T) {
	project := setupDocker(t)
	gitRun(t, "init", "-qb", "feat/login", project)
	mkdir(t, project+"/src")
	t.Chdir(project + "/src")
	rows := strings.Split(runCLI(t, 0, "", "d", "list").out, "\n")
	if len(rows) != 4 {
		t.Fatalf("unexpected docker list: %q", rows)
	}
	checkContains(t, rows[0], "STATUS", "BRANCH")
	checkContains(t, rows[1], "* acme/api", "3000→8080", "healthy", "feat/login", "work-web-1")
	checkContains(t, rows[2], "running", "lab-web")
	checkAbsent(t, "container.rows")
	runCLI(t, 0, "", "d", "shell")
	first, _, _ := strings.Cut(readFile(t, "container.rows"), "\n")
	checkContains(t, first, webID, "* acme/api", "feat/login")
	checkContains(t, runCLI(t, 0, "", "d", "--here", "shell", "web").out, webID)
	checkContains(t, runCLI(t, 1, "", "d", "logs", "--here", "lab").err, "current Compose project")
	t.Setenv("endpoint", "ssh://other")
	runCLI(t, 1, "", "d", "list", "--here")
	remote := runCLI(t, 0, "", "d", "list").out
	if strings.Contains(remote, "feat/login") || strings.Contains(remote, "* acme/api") {
		t.Fatal(remote)
	}
}

func TestDockerHereStoppedNestedProject(t *testing.T) {
	project := setupDocker(t)
	mkdir(t, project+"/nested")
	t.Chdir(project + "/nested")
	checkContains(t, runCLI(t, 1, "", "d", "exec", "--here", "api", "--", "pwd").err, "current Compose project")
	checkAbsent(t, os.Getenv("HOME")+"/invoked")
	rows := runCLI(t, 0, "", "d", "list", "--here", "--all").out
	checkContains(t, rows, "worker")
	if strings.Contains(rows, "work-web-1") {
		t.Fatal("included parent project")
	}
}

func TestDockerInfoAndLogs(t *testing.T) {
	setupDocker(t)
	checkContains(t, runCLI(t, 0, "", "d", "info", "acme").out,
		"work-web-1", "acme/api", "shop/api:latest", "healthy", "Uptime", "3000→8080", "Mount", `bind "/src" → "/app" (ro)`)
	checkContains(t, runCLI(t, 0, "", "d", "info", "--all", "worker").out, "exited (23)")
	checkContains(t, runCLI(t, 0, "", "d", "list", "--all").out, "restarting (1)", "exited (23)")
	runCLI(t, 1, "", "d", "logs", "worker")
	runCLI(t, 2, "", "d", "shell", "--all", "worker")
	for _, tc := range []struct{ args, want string }{
		{"--all worker", "logs\n--tail\n100\nworker-id\n"},
		{"--all --since 5m broken", "logs\n--since\n5m\ncrash-id\n"},
		{"api --since 5m", "logs\n--since\n5m\n--follow\n" + webID + "\n"},
	} {
		checkEqual(t, runCLI(t, 0, "", append([]string{"d", "logs"}, strings.Fields(tc.args)...)...).out, tc.want)
	}
	checkAbsent(t, "container.rows")
}

func TestDockerExec(t *testing.T) {
	setupDocker(t)
	for _, args := range []string{"api", "api --", "api lab -- pwd"} {
		runCLI(t, 2, "", append([]string{"d", "exec"}, strings.Fields(args)...)...)
	}
	checkAbsent(t, "invoked", "inspected")
	t.Setenv("DOCKER_CLI_HINTS", "true")
	t.Setenv("action_status", "17")
	out := runCLI(t, 17, "", "d", "exec", "api", "--", "bin/rails", "c", "--flag", "a b", "", "; echo never").out
	checkEqual(t, out, "exec\n-i\n"+webID+"\nbin/rails\nc\n--flag\na b\n\n; echo never\n")
	checkEqual(t, readFile(t, "hints"), "false\n")
	t.Setenv("target", labID)
	t.Setenv("action_status", "")
	checkEqual(t, runCLI(t, 0, "", "d", "exec", "--", "pwd").out, "exec\n-i\n"+labID+"\npwd\n")
	runCLI(t, 0, "", "d", "logs", "api")
	checkEqual(t, readFile(t, "hints"), "true\n")
}

func TestDockerCopyAndRejectInvalidSelections(t *testing.T) {
	setupDocker(t)
	t.Setenv("key", "ctrl-x")
	runCLI(t, 1, "", "d", "shell")
	t.Setenv("target", "forged")
	t.Setenv("key", "")
	runCLI(t, 1, "", "d", "shell")
	t.Setenv("target", webID)
	t.Setenv("second", labID)
	runCLI(t, 1, "", "d", "shell")
	t.Setenv("second", "")
	t.Setenv("key", "ctrl-y")
	runCLI(t, 0, "", "d")
	checkEqual(t, readFile(t, "clipboard"), "work-web-1")
	checkAbsent(t, "invoked", "action.rows")
}

func TestDockerStopRestart(t *testing.T) {
	setupDocker(t)
	checkContains(t, runCLI(t, 0, "", "d", "stop", "api").err, "dev", "work-web-1", webID, "y/N")
	t.Setenv("changed", "dev ssh://other")
	checkContains(t, runCLI(t, 1, "y\n", "d", "restart", "api").err, "Docker target changed")
	checkAbsent(t, "invoked")
	t.Setenv("changed", "")
	t.Setenv("action", "restart")
	checkEqual(t, runCLI(t, 0, "y\n", "d", "api").out, "restart\n"+webID+"\n")
	t.Setenv("action_status", "8")
	checkEqual(t, runCLI(t, 8, "y\n", "d", "stop", "lab").out, "stop\n"+labID+"\n")
}

func TestDockerRemoval(t *testing.T) {
	setupDocker(t)
	t.Setenv("target", "worker-id")
	checkContains(t, runCLI(t, 0, "n\n", "d", "rm", "worker").err, "worker", "exited (23)", "discard")
	checkContains(t, readFile(t, "container.args"), "--multi", "Tab: select multiple")
	t.Setenv("cancel", "container")
	runCLI(t, 0, "y\n", "d", "rm")
	t.Setenv("cancel", "")
	t.Setenv("target", "forged")
	runCLI(t, 1, "y\n", "d", "rm")
	t.Setenv("target", webID)
	t.Setenv("second", "forged")
	for _, key := range []string{"", "ctrl-y"} {
		t.Setenv("key", key)
		checkEqual(t, runCLI(t, 1, "y\n", "d", "rm", "web").err, "Unexpected selection from fzf.\n")
	}
	checkAbsent(t, "clipboard", "invoked")
	t.Setenv("second", labID)
	runCLI(t, 0, "y\n", "d", "rm", "web")
	if !strings.HasPrefix(readFile(t, "container.rows"), labID) {
		t.Fatal("picker order should differ from selection order")
	}
	checkEqual(t, readFile(t, "clipboard"), "work-web-1\nlab-web")
	checkAbsent(t, "invoked")
	t.Setenv("key", "")
	runCLI(t, 0, "y\n", "d", "rm", "web")
	checkEqual(t, readFile(t, "invoked"), "rm\n--force\n"+webID+"\n"+labID+"\n")
}
