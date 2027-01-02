package cli_test

import (
	"net"
	"slices"
	"strconv"
	"strings"
	"testing"
)

func setupPorts(t *testing.T) string {
	t.Helper()
	home := setupCLI(t)
	t.Setenv("PATH", home+"/bin")
	t.Setenv("listeners", "123")
	t.Setenv("workdir", "")
	t.Setenv("pick", "")
	t.Setenv("key", "")
	stub(t, "lsof", `echo "$*" >>calls
case "$*" in
*-Fpcn) printf '%s\n' p123 cnode "n[::1]:3000" "n*:3000" "n*:http" ;;
*"-p 456 -d cwd -Fn0") printf 'p456\0\nfcwd\0n%s\0\n' "$other_workdir" ;;
*-Fpn0) printf 'p123\0\nfcwd\0n%s\0\n' "$workdir"; printf 'p456\0\nfcwd\0n%s\0\n' "$other_workdir" ;;
*-Fn0) printf 'p123\0\nfcwd\0n%s\0\n' "$workdir" ;;
*) printf '%s\n' "$listeners" ;;
esac`)
	stub(t, "fzf", `/bin/cat >rows
printf '%s\n' "$@" >args
if [[ "$*" == *--no-multi* ]]; then /bin/cat rows
elif [[ -n "$pick" ]]; then printf '%s\n' "$key"; /usr/bin/grep -- "$pick" rows || exit 99
else exit 130; fi`)
	for _, name := range []string{"kill", "ps", "wslview"} {
		stub(t, name, `echo "${0##*/} $*"`)
	}
	stub(t, "pbcopy", "/bin/cat >clipboard")
	return home
}

func TestPortListeners(t *testing.T) {
	setupPorts(t)
	checkEqual(t, runCLI(t, 0, "", "port", "kill", "3000", "--force").out, "kill -KILL 123\n")
	t.Setenv("listeners", "123\n456")
	checkEqual(t, runCLI(t, 0, "", "pt", "kill", "1").out, "kill -TERM 123\nkill -TERM 456\n")
	checkEqual(t, readFile(t, "calls"), `-nP -t -iTCP:3000 -sTCP:LISTEN
-nP -t -iTCP:1 -sTCP:LISTEN
`)
	t.Setenv("listeners", "")
	checkContains(t, runCLI(t, 1, "", "port", "kill", "8080").err, "no visible listener on TCP port 8080")
	for _, pid := range []string{"0", "-1", "042", "2147483648", "bad"} {
		t.Setenv("listeners", "123\n"+pid)
		checkEqual(t, runCLI(t, 1, "", "port", "kill", "8080").out, "")
	}
}

func TestInvalidPortArguments(t *testing.T) {
	setupPorts(t)
	for _, args := range []string{"kill", "find", "pick", "other", "info 3000 --force", "kill 3000 --all"} {
		runCLI(t, 2, "", append([]string{"pt"}, strings.Fields(args)...)...)
	}
	for _, action := range []string{"pt", "port kill", "pt list", "pt info", "pt cd", "pt find", "pt open"} {
		runCLI(t, 2, "", append(strings.Fields(action), "80", "81")...)
		runCLI(t, 2, "", append(strings.Fields(action), "65536")...)
	}
	for _, port := range []string{"", "0", "08", "+1", "-1", "80,81", "80-90", "http"} {
		checkContains(t, runCLI(t, 2, "", "pt", "kill", port).err, "Error:")
	}
	checkAbsent(t, "calls")
}

func TestPortScreen(t *testing.T) {
	work := setupPorts(t) + "/Lee's project"
	mkdir(t, work)
	t.Setenv("workdir", work)
	t.Setenv("pick", "^3000 ")
	for _, args := range []struct{ command, key, want string }{
		{"port 3000", "ctrl-d", work},
		{"pt", "", "wslview http://localhost:3000"},
		{"p 3000", "ctrl-y", ""},
	} {
		t.Setenv("key", args.key)
		checkEqual(t, strings.TrimSuffix(runCLI(t, 0, "", strings.Fields(args.command)...).out, "\n"), args.want)
		checkContains(t, readFile(t, "rows"), "PID 123", work)
	}
	checkEqual(t, readFile(t, "clipboard"), "http://localhost:3000")
	t.Setenv("key", "ctrl-v")
	checkContains(t, runCLI(t, 1, "", "pt").err, "not a Docker container")
}

func TestPortDeletedDirectory(t *testing.T) {
	home := setupPorts(t)
	t.Setenv("workdir", home+"/gone")
	t.Setenv("pick", "^3000 ")
	runCLI(t, 0, "", "pt")
	checkContains(t, readFile(t, "rows"), "gone (deleted)")
}

func TestPortStop(t *testing.T) {
	setupPorts(t)
	stub(t, "lsof", `[[ -e stopped ]] && exit 0
[[ "$*" == *-Fpcn ]] && printf '%s\n' p999999999 cnode n*:3000`)
	stub(t, "kill", `echo "$*" >>kills; : >stopped`)
	t.Setenv("pick", "^3000 ")
	t.Setenv("key", "ctrl-k")
	runCLI(t, 0, "", "pt")
	checkEqual(t, readFile(t, "kills"), "-TERM 999999999\n")
}

func TestPortStopDocker(t *testing.T) {
	setupPorts(t)
	stub(t, "lsof", `[[ "$*" == *-Fpcn ]] && printf '%s\n' p123 ccom.docke n*:8080`)
	stub(t, "docker", `case "$*" in
"context inspect"*) echo default unix:///var/run/docker.sock ;;
ps*) [[ -e stopped ]] || echo abc ;;
"container inspect"*) printf '%s\n' \
 '{"id":"abc","name":"/web","state":"running","service":"app","ports":{"80/tcp":[{"hostIp":"","hostPort":"8080"}]}}' ;;
stop*) echo "$*" >>stops; : >stopped ;;
esac`)
	checkContains(t, runCLI(t, 0, "", "pt", "list").out, "app (web)", "http://localhost:8080  web\n")
	t.Setenv("pick", "^8080 ")
	t.Setenv("key", "ctrl-k")
	checkContains(t, runCLI(t, 1, "", "pt").err, "forwards container ports")
	checkEqual(t, readFile(t, "stops"), "stop abc\n")
	checkAbsent(t, "kills")
}

func TestPortSelection(t *testing.T) {
	setupPorts(t)
	stub(t, "fzf", "exit 130")
	for _, args := range []string{"port", "pt", "p", "pt 3000", "pt open", "pt info", "pt cd"} {
		checkEqual(t, runCLI(t, 130, "", strings.Fields(args)...).out, "")
	}
	stub(t, "fzf", "echo; echo '8080 other PID 42'")
	checkContains(t, runCLI(t, 1, "", "pt").err, "Unexpected selection")
	t.Setenv("listeners", "")
	stub(t, "lsof", "exit 1")
	checkContains(t, runCLI(t, 1, "", "pt", "3000").err, "no visible listener on TCP port 3000")
	checkAbsent(t, "clipboard")
}

func TestPortDirectActions(t *testing.T) {
	work := setupPorts(t) + "/work tree\nsecond line"
	mkdir(t, work)
	t.Setenv("workdir", work)
	checkEqual(t, runCmd(t, 0, "", "/bin/bash", "-ec", `eval "$(my init bash)"; my pt cd; pwd`).out, work+"\n")
	for _, suffix := range [][]string{{}, {"3000"}} {
		checkEqual(t, runCLI(t, 0, "", append([]string{"pt", "info"}, suffix...)...).out,
			"ps -ww -p 123 -o pid,ppid,command\nCWD: "+work+"\n")
		checkEqual(t, runCLI(t, 0, "", append([]string{"pt", "cd"}, suffix...)...).out, work+"\n")
	}
	checkEqual(t, runCLI(t, 0, "", "pt", "open").out, "wslview http://localhost:3000\n")
	checkEqual(t, runCLI(t, 0, "", "pt", "open", "8080").out, "wslview http://localhost:8080\n")
	t.Setenv("workdir", "")
	checkContains(t, runCLI(t, 1, "", "pt", "cd", "3000").err, "cannot read working directory")
	t.Setenv("listeners", "123\n456")
	checkContains(t, runCLI(t, 1, "", "pt", "cd", "3000").err, "multiple listeners")
}

func TestFindPort(t *testing.T) {
	setupCLI(t)
	var config net.ListenConfig
	listen := func(port string) int {
		t.Helper()
		ln, err := config.Listen(t.Context(), "tcp4", "127.0.0.1:"+port)
		if err != nil {
			t.Fatal(err)
		}
		t.Cleanup(func() {
			if err := ln.Close(); err != nil {
				t.Error(err)
			}
		})
		addr, ok := ln.Addr().(*net.TCPAddr)
		if !ok {
			t.Fatal("missing TCP address")
		}
		return addr.Port
	}
	start := listen("0")
	find := func(port int) int {
		t.Helper()
		found, err := strconv.Atoi(strings.TrimSpace(runCLI(t, 0, "", "pt", "find", strconv.Itoa(port)).out))
		if err != nil {
			t.Fatal(err)
		}
		return found
	}
	if start == 65535 {
		t.Skip("no room for a higher port")
	}
	found := find(start)
	if found <= start || find(found) != found {
		t.Fatalf("busy port %d, found %d", start, found)
	}
	listen(strconv.Itoa(found))
}

func checkMenu(t *testing.T, file, want string) {
	t.Helper()
	var actions []string
	for line := range strings.Lines(readFile(t, file)) {
		name, _, _ := strings.Cut(line, " ")
		actions = append(actions, name)
	}
	slices.Sort(actions)
	checkEqual(t, strings.Join(actions, " "), want)
}

func TestPortRoutesComeFirst(t *testing.T) {
	home := setupPorts(t)
	writeFile(t, home+"/.config/my/traefik/routes.json",
		`{"routes":[{"host":"shop.localhost","port":"9000","root":"`+home+`"}]}`)
	stub(t, "lsof", `[[ "$*" == *-Fpcn ]] && printf '%s\n' p1 cnode n*:3000 p2 cruby n*:9000`)
	stub(t, "docker", `case "$*" in
"context inspect"*) echo default unix:///var/run/docker.sock ;;
"ps --all"*) echo "proxy running $HOME/.config/my/traefik/dynamic" ;;
"port proxy 80/tcp") echo 127.0.0.1:8888 ;;
esac`)
	t.Setenv("pick", "^9000 ")
	checkEqual(t, runCLI(t, 0, "", "pt").out, "wslview http://shop.localhost:8888\n")
	first, _, _ := strings.Cut(readFile(t, "rows"), "\n")
	checkContains(t, first, "9000 ", "ruby")
	listed := strings.Split(runCLI(t, 0, "", "pt", "list").out, "\n")
	checkContains(t, listed[1], "9000 ", "ruby", "http://shop.localhost:8888", "PID 2")
}

func TestPortHidesApps(t *testing.T) {
	home := setupPorts(t)
	mkdir(t, home+"/shop/.devcontainer")
	stub(t, "lsof", `case "$*" in
*-Fpcn) printf '%s\n' p1 ccodex n*:4000 p2 cnode n*:3000 p3 cruby n*:5000 ;;
*-Fpn0) printf 'p1\0\nn/\0\np2\0\nn%s\0\np3\0\nn%s\0\n' "$HOME/shop" "$HOME/gone/.devcontainer" ;;
esac`)
	stub(t, "fzf", `printf '%s\n' "$@" >args; /bin/cat >rows; exit 130`)
	runCLI(t, 130, "", "pt")
	rows := readFile(t, "rows")
	checkContains(t, rows, "gone (deleted)", "3000 ", "shop")
	if strings.Contains(rows, "codex") {
		t.Errorf("listed an app port: %s", rows)
	}
	checkContains(t, readFile(t, "args"), "1 app ports hidden, show them with --all")
	listed := runCLI(t, 0, "", "pt", "list")
	checkEqual(t, listed.out, `PORT  NAME  WHERE           URL                    OWNER
5000  ruby  gone (deleted)  http://localhost:5000  PID 3
3000  node  shop            http://localhost:3000  PID 2
`)
	checkEqual(t, listed.err, "1 app ports hidden, show them with --all\n")
	for _, args := range []string{"pt -a", "pt --all", "pt 4000"} {
		runCLI(t, 130, "", strings.Fields(args)...)
		checkContains(t, readFile(t, "rows"), "codex")
		listed := runCLI(t, 0, "", append([]string{"pt", "list"}, strings.Fields(args)[1:]...)...)
		checkContains(t, listed.out, "codex", "PID 1")
		checkEqual(t, listed.err, "")
	}
	stub(t, "lsof", `case "$*" in
*-Fpcn) printf '%s\n' p1 ccodex n*:4000 ;;
*-Fpn0) printf 'p1\0\nn/\0\n' ;;
esac`)
	for _, args := range []string{"pt", "pt list"} {
		checkContains(t, runCLI(t, 1, "", strings.Fields(args)...).err, "only app ports are listening, show them with --all")
	}
	checkContains(t, runCLI(t, 1, "", "pt", "list", "3000").err, "no visible listener on TCP port 3000")
}
