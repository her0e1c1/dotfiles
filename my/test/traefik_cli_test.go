package cli_test

import (
	"os"
	"strings"
	"sync"
	"testing"
)

func setupTraefik(t *testing.T) string {
	t.Helper()
	home := setupCLI(t)
	t.Setenv("GIT_CEILING_DIRECTORIES", home)
	routes := home + "/.config/my/traefik/dynamic/routes.toml"
	t.Setenv("routes", routes)
	mkdir(t, "shop")
	t.Chdir("shop")
	stub(t, "docker", `cd "$HOME/shop" || exit 99
echo "$*" >>calls
case "$*" in
`+dockerContextCase+`
"ps --all "*)
  [[ ! -e proxy ]] || echo "proxy running ${owner:-${routes%/*}}" ;;
"port proxy 80/tcp") cat proxy ;;
"info --format "*) echo "Docker Desktop" ;;
"network ls "*) [[ ! -e network ]] || echo network-id ;;
"network create "*) touch network ;;
"network rm network-id") rm network ;;
"network inspect "*)
  members=()
  [[ ! -e proxy ]] || members+=('"proxy":{"Name":"traefik","EndpointID":"p"}')
  [[ ! -e connected ]] || members+=('"app":{"Name":"shop-web","EndpointID":"'"$(<connected)"'"}')
  IFS=,
  echo "{${members[*]}}" ;;
"network connect traefik app") echo new >connected ;;
"network disconnect network-id app") rm connected ;;
"run -d "*)
  [[ -z $fail ]] || exit 125
  [[ $* =~ (127\.0\.0\.1:[0-9]+):80 ]] || exit 98
  echo "${BASH_REMATCH[1]}" >proxy
  echo proxy ;;
"rm --force proxy") rm proxy ;;
"logs --tail 100 --follow proxy") echo "proxy log" ;;
"ps --quiet "*status=running) echo app ;;
"container inspect "*ExposedPorts*" app")
  if [[ -n $exposed ]]; then echo "$exposed"; exit; fi
  echo '{"3000/tcp":{},"53/udp":{}}' ;;
"container inspect "*" app")
  if [[ -f containers ]]; then cat containers; exit; fi
  echo '{"id":"app","name":"/shop-web","state":"running","project":"shop","service":"web"}' ;;
*) echo "unexpected docker $*" >&2; exit 99 ;;
esac`)
	stub(t, "lsof", `case "$2" in
-iTCP:*) [[ -z $absent ]] || exit 1; echo "n*:${2#-iTCP:}" ;;
-iTCP) printf 'p123\ncnode\nn*:5173\n' ;;
*) [[ -n $listener ]] || exit 1; echo "n*:$listener" ;;
esac`)
	stubPicker(t)
	return routes
}

func TestTraefikStart(t *testing.T) {
	setupTraefik(t)
	t.Setenv("fail", "1")
	runCLI(t, 1, "", "traefik", "start")
	checkAbsent(t, "proxy", "network")
	t.Setenv("fail", "")
	runCLI(t, 0, "", "traefik", "start", "9999")
	checkContains(t, runCLI(t, 0, "", "traefik", "start").out, "127.0.0.1:9999")
	checkContains(t, runCLI(t, 1, "", "traefik", "start", "8888").err, "9999", "8888")
	calls := readFile(t, "calls")
	checkContains(t, calls, "127.0.0.1:9999:80 traefik:v3")
	if strings.Count(calls, "\nrun ") != 2 {
		t.Fatalf("expected only one retry:\n%s", calls)
	}
	for _, arg := range []string{"docker.sock", "--api", "--providers.docker"} {
		if strings.Contains(calls, arg) {
			t.Errorf("unexpected %s in %s", arg, calls)
		}
	}
}

func TestTraefikForeignProxy(t *testing.T) {
	setupTraefik(t)
	writeFile(t, "proxy", "127.0.0.1:9988\n")
	t.Setenv("owner", "/unrelated")
	for _, action := range []string{"start", "stop"} {
		checkContains(t, runCLI(t, 1, "", "traefik", action).err, "not managed")
	}
	checkEqual(t, readFile(t, "proxy"), "127.0.0.1:9988\n")
	calls := readFile(t, "calls")
	for _, action := range []string{"run", "rm", "network"} {
		if strings.Contains(calls, "\n"+action+" ") {
			t.Errorf("unexpected %s in %s", action, calls)
		}
	}
}

func TestTraefikAddAndList(t *testing.T) {
	routes := setupTraefik(t)
	checkContains(t, runCLI(t, 0, "", "traefik", "new", "api", "8080").err, "http://api.shop.localhost:8888")
	checkContains(t, runCLI(t, 1, "", "traefik", "new", "api", "8081").err, "8080", "--host")
	checkContains(t, readFile(t, routes), "Host(`api.shop.localhost`)", "http://host.docker.internal:8080")
	mkdir(t, "../other")
	t.Chdir("../other")
	runCLI(t, 0, "", "traefik", "new", "5173")
	here := runCLI(t, 0, "", "traefik", "list", "--here").out
	checkContains(t, here, "other.localhost:8888", "5173")
	if strings.Contains(here, "api.shop") {
		t.Fatal(here)
	}
	all := runCLI(t, 0, "", "traefik", "list").out
	checkContains(t, all, "api.shop.localhost:8888", "8080", "other.localhost:8888", "5173")
}

func TestTraefikPicker(t *testing.T) {
	setupTraefik(t)
	stub(t, "wslview", `echo "open $*"`)
	stub(t, "pbcopy", `cat >clipboard`)
	const address = "http://demo.localhost:8888"
	runCLI(t, 0, "", "traefik", "new", "3000", "--host", "demo")
	runCLI(t, 130, "", "traefik", "rm")
	row := readFile(t, "../candidates")
	checkContains(t, row, address)
	checkAbsent(t, "clipboard")
	writeFile(t, "../selection", "\x00"+row)
	checkEqual(t, runCLI(t, 0, "", "traefik", "open").out, "open "+address+"\n")
	writeFile(t, "../selection", "ctrl-y\x00"+row)
	runCLI(t, 0, "", "traefik")
	checkEqual(t, readFile(t, "clipboard"), address)
	writeFile(t, "clipboard", "")
	runCLI(t, 0, "", "traefik", "copy", "3000")
	checkEqual(t, readFile(t, "clipboard"), address)
}

func TestTraefikDockerRoutes(t *testing.T) {
	routes := setupTraefik(t)
	res := runCLI(t, 0, "", "traefik", "docker", "api", "--container", "web")
	checkContains(t, res.err, "api.shop.localhost:8888", "shop-web:3000")
	checkContains(t, readFile(t, routes), "http://shop-web:3000")
	runCLI(t, 0, "", "traefik", "docker", "admin", "--container", "web", "--port", "9000")
	runCLI(t, 0, "", "traefik", "rm", "api")
	checkEqual(t, readFile(t, "connected"), "new\n")
	runCLI(t, 0, "", "traefik", "rm", "admin")
	checkAbsent(t, "connected")
	checkEqual(t, readFile(t, "proxy"), "127.0.0.1:8888\n")
	runCLI(t, 0, "", "traefik", "docker", "--container", "web")
	runCLI(t, 0, "", "traefik", "stop")
	checkAbsent(t, "connected", "network", "proxy")
	checkEqual(t, readFile(t, routes), "[http]\n")
}

func TestTraefikExistingConnection(t *testing.T) {
	setupTraefik(t)
	writeFile(t, "network", "")
	writeFile(t, "connected", "existing")
	for _, action := range [][]string{{"rm", "shop"}, {"stop"}} {
		runCLI(t, 0, "", "traefik", "docker", "--container", "web")
		runCLI(t, 0, "", append([]string{"traefik"}, action...)...)
		checkEqual(t, readFile(t, "connected"), "existing")
	}
	checkAbsent(t, "proxy")
	calls := readFile(t, "calls")
	if !exists(t, "network") || strings.Contains(calls, "network connect") ||
		strings.Contains(calls, "network disconnect") {
		t.Fatal(calls)
	}
}

func TestTraefikReplacedConnection(t *testing.T) {
	setupTraefik(t)
	runCLI(t, 0, "", "traefik", "docker", "--container", "web")
	checkEqual(t, readFile(t, "connected"), "new\n")
	writeFile(t, "connected", "reconnected")
	runCLI(t, 0, "", "traefik", "rm", "shop")
	checkEqual(t, readFile(t, "connected"), "reconnected")
}

func TestTraefikDoctorAndLogs(t *testing.T) {
	setupTraefik(t)
	stub(t, "curl", `printf '%s\n' "$@" >probe
echo "${code:-200}"`)
	runCLI(t, 0, "", "traefik", "new", "3000")
	checkContains(t, runCLI(t, 0, "", "traefik", "doctor").out, "shop.localhost:8888", "HTTP 200")
	checkContains(t, readFile(t, "probe"), "\n-I\n", "Host: shop.localhost:8888\n", "http://127.0.0.1:8888/\n")
	t.Setenv("code", "502")
	checkContains(t, runCLI(t, 1, "", "traefik", "doctor").err, "shop.localhost", "HTTP 502")
	checkEqual(t, runCLI(t, 0, "", "traefik", "logs").out, "proxy log\n")
}

func TestTraefikRejectsArgumentsAndRemoteDocker(t *testing.T) {
	setupTraefik(t)
	runCLI(t, 2, "", "traefik", "start", "0")
	runCLI(t, 2, "", "traefik", "new", "web", "65536")
	runCLI(t, 2, "", "traefik", "run", "--")
	checkAbsent(t, "calls")
	t.Setenv("endpoint", "ssh://remote")
	checkContains(t, runCLI(t, 1, "", "traefik", "run", "--", "touch", "ran").err, "local Docker")
	checkAbsent(t, "ran", "network")
}

func TestTraefikRunCleanup(t *testing.T) {
	routes := setupTraefik(t)
	runCLI(t, 0, "", "traefik", "new", "api", "8080")
	before := readFile(t, routes)
	runCLI(t, 42, "", "traefik", "run", "--", "bash", "-c", "exit 42")
	t.Setenv("listener", "5173")
	const script = `for ((i=0; i<200; i++)); do
  grep -q web.shop.localhost "$routes" && exit 23
  sleep 0.01
done
exit 99`
	res := runCLI(t, 23, script, "traefik", "run", "web", "--", "bash", "-s")
	checkContains(t, res.err, "web.shop.localhost:8888", "5173")
	checkEqual(t, readFile(t, routes), before)
}

func TestTraefikConcurrentRegistrations(t *testing.T) {
	routes := setupTraefik(t)
	var group sync.WaitGroup
	for service, port := range map[string]string{"web": "5173", "api": "8080"} {
		group.Go(func() {
			out, err := myCommand(t.Context(), "traefik", "new", service, port).CombinedOutput()
			if err != nil {
				t.Errorf("new %s: %v\n%s", service, err, out)
			}
		})
	}
	group.Wait()
	if calls := readFile(t, "calls"); strings.Count(calls, "\nrun ") != 1 {
		t.Fatalf("expected one launch:\n%s", calls)
	}
	checkContains(t, readFile(t, routes), "http://host.docker.internal:5173", "http://host.docker.internal:8080")
	checkContains(t, runCLI(t, 0, "", "traefik", "status").out, "2 routes")
}

func TestTraefikHostPorts(t *testing.T) {
	setupTraefik(t)
	t.Setenv("absent", "1")
	checkContains(t, runCLI(t, 1, "", "traefik", "new", "65530").err, "no visible TCP listener")
	checkAbsent(t, "proxy")
	t.Setenv("absent", "")
	stub(t, "fzf", `printf '%s\n' "$@" >header; tee candidates | head -1`)
	checkContains(t, runCLI(t, 0, "", "traefik", "new").err, "host.docker.internal:5173")
	checkContains(t, readFile(t, "header"), "PORT", "NAME", "WHERE", "URL", "OWNER")
	checkContains(t, readFile(t, "candidates"), "http://localhost:5173", "PID ")
	checkContains(t, runCLI(t, 1, "", "traefik", "new", "web", "8888").err, "own port")
	if err := os.Remove("proxy"); err != nil {
		t.Fatal(err)
	}
	checkContains(t, runCLI(t, 1, "", "traefik", "start", "5173").err, "different port")
	checkAbsent(t, "proxy")
}

func TestTraefikChangedEndpoint(t *testing.T) {
	routes := setupTraefik(t)
	runCLI(t, 0, "", "traefik", "new", "3000")
	t.Setenv("endpoint", "unix:///other.sock")
	checkContains(t, runCLI(t, 1, "", "traefik", "stop").err, "switch Docker")
	checkEqual(t, readFile(t, "proxy"), "127.0.0.1:8888\n")
	checkContains(t, readFile(t, routes), "http://host.docker.internal:3000")
}

func TestTraefikDockerHere(t *testing.T) {
	setupTraefik(t)
	parent := os.Getenv("HOME")
	main := parent + "/shop"
	pr := main + "/.worktrees/pr-123"
	compose := pr + "/server"
	gitRun(t, "init", "-q", "-b", "main", main)
	gitRun(t, "-C", main, "commit", "-qm", "init", "--allow-empty")
	gitRun(t, "-C", main, "worktree", "add", "-q", "--detach", pr)
	mkdir(t, compose)
	writeFile(t, "containers", `{"id":"app","name":"web-main","state":"running","directory":"`+main+`"}
{"id":"app","name":"web-pr","state":"running","directory":"`+compose+`"}
{"id":"app","name":"web-standalone","state":"running"}
{"id":"app","name":"web-project","state":"running","directory":"`+parent+`"}
`)
	for dir, want := range map[string]string{main: "web-main", pr: "web-pr", parent: "web-project"} {
		t.Chdir(dir)
		res := runCLI(t, 0, "", "traefik", "docker", "--here", "--container", "web", "--port", "3000", "--host", want)
		checkContains(t, res.err, "-> "+want+":3000")
	}
}

func TestTraefikDockerRequiresSelectionWithoutQuery(t *testing.T) {
	setupTraefik(t)
	runCLI(t, 130, "", "traefik", "docker")
	checkContains(t, readFile(t, "../candidates"), "shop-web")
	checkAbsent(t, "proxy", "network")
}

func TestTraefikDockerCanceledPortPicker(t *testing.T) {
	setupTraefik(t)
	t.Setenv("exposed", `{"3000/tcp":{},"8080/tcp":{}}`)
	runCLI(t, 130, "", "traefik", "docker", "--container", "web")
	checkEqual(t, readFile(t, "../candidates"), "3000\n8080\n")
	checkAbsent(t, "proxy", "network")
}
