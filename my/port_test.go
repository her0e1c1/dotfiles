package main

import (
	"net"
	"slices"
	"strconv"
	"strings"
	"testing"
)

func FuzzParsePort(f *testing.F) {
	for _, number := range []string{"", "0", "1", "080", "+80", "65535", "65536", "１２"} {
		f.Add(number)
	}
	f.Fuzz(func(t *testing.T, number string) {
		n, err := strconv.Atoi(number)
		valid := err == nil && n >= 1 && n <= 65535 && strconv.Itoa(n) == number
		got, ok := parsePort(number)
		if ok != valid {
			t.Fatalf("parsePort(%q) accepted = %v, want %v", number, ok, valid)
		}
		if ok && got != n {
			t.Fatalf("parsePort(%q) = %d, want %d", number, got, n)
		}
	})
}

func setupPorts(t *testing.T) string {
	t.Helper()
	home := setupCLI(t)
	t.Setenv("PATH", home+"/bin")
	t.Setenv("listeners", "123")
	t.Setenv("workdir", "")
	t.Setenv("action", "")
	stub(t, "lsof", `echo "$*" >>calls
case "$*" in
*-Fpcn) printf '%s\n' p123 cnode "n[::1]:3000" "n*:3000" "n*:http" ;;
*"-p 456 -d cwd -Fn0") printf 'p456\0\nfcwd\0n%s\0\n' "$other_workdir" ;;
*-Fn0) printf 'p123\0\nfcwd\0n%s\0\n' "$workdir" ;;
*) printf '%s\n' "$listeners" ;;
esac`)
	stub(t, "fzf", `/bin/cat >rows
printf '%s\n' "$@" >args
if [[ "$*" == *"TCP > "* ]]; then /bin/cat rows
elif [[ -n "$action" ]]; then /usr/bin/grep "^$action " rows || exit 99
else exit 130; fi`)
	for _, name := range []string{"kill", "ps", "wslview"} {
		stub(t, name, `echo "${0##*/} $*"`)
	}
	stub(t, "pbcopy", "/bin/cat >clipboard")
	return home
}

func TestPortListeners(t *testing.T) {
	setupPorts(t)
	runCLI(t, 0, "", "port", "list")
	runCLI(t, 0, "", "pt", "list", "65535")
	checkEqual(t, runCLI(t, 0, "", "port", "kill", "3000", "--force").out, "kill -KILL 123\n")
	t.Setenv("listeners", "123\n456")
	checkEqual(t, runCLI(t, 0, "", "pt", "kill", "1").out, "kill -TERM 123\nkill -TERM 456\n")
	checkEqual(t, readFile(t, "calls"), `-nP -iTCP -sTCP:LISTEN
-nP -iTCP:65535 -sTCP:LISTEN
-nP -t -iTCP:3000 -sTCP:LISTEN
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
	for _, args := range []string{"kill", "find", "pick", "other", "info 3000 --force"} {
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

func TestPortActions(t *testing.T) {
	work := setupPorts(t) + "/Lee's project"
	mkdir(t, work)
	t.Setenv("workdir", work)
	for _, args := range []struct{ command, action, want string }{
		{"port 3000", "cd", work},
		{"pt 3000", "open", "wslview http://localhost:3000"},
		{"p 3000", "copy", ""},
		{"pt", "cd", work},
		{"port", "open", "wslview http://localhost:3000"},
	} {
		t.Setenv("action", args.action)
		checkEqual(t, strings.TrimSuffix(runCLI(t, 0, "", strings.Fields(args.command)...).out, "\n"), args.want)
		checkContains(t, readFile(t, "rows"), "PID 123", work)
		checkMenu(t, "rows", "cd copy open")
	}
	checkEqual(t, readFile(t, "clipboard"), "http://localhost:3000")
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

func TestPortSelection(t *testing.T) {
	setupPorts(t)
	stub(t, "fzf", "exit 130")
	for _, args := range []string{"port", "pt", "p", "pt open", "pt info", "pt cd"} {
		checkEqual(t, runCLI(t, 130, "", strings.Fields(args)...).out, "")
	}
	stub(t, "fzf", "exit 0")
	runCLI(t, 1, "", "pt", "open")
	stub(t, "fzf", "echo '8080 other PID 42'")
	runCLI(t, 1, "", "pt", "open")
	checkAbsent(t, "clipboard")
}

func TestPortMenuFailure(t *testing.T) {
	setupPorts(t)
	for _, args := range []string{"pt 3000", "p"} {
		checkEqual(t, runCLI(t, 0, "", strings.Fields(args)...).out, "")
		checkMenu(t, "rows", "copy open")
	}
	stub(t, "fzf", "echo 'kill 123'")
	checkContains(t, runCLI(t, 1, "", "pt", "3000").err, "Unexpected selection")
	t.Setenv("listeners", "")
	checkContains(t, runCLI(t, 1, "", "pt", "3000").err, "no visible listener on TCP port 3000")
	checkAbsent(t, "clipboard")
}

func TestPortDirectoryPreview(t *testing.T) {
	home := setupPorts(t)
	for key, path := range map[string]string{"workdir": home + "/one", "other_workdir": home + "/two"} {
		mkdir(t, path)
		t.Setenv(key, path)
	}
	t.Setenv("listeners", "123\n456")
	t.Setenv("action", "cd .*PID 456")
	checkEqual(t, runCLI(t, 0, "", "pt", "3000").out, home+"/two\n")
	args := readFile(t, "args")
	if strings.Contains(args, "--header") {
		t.Fatal("unexpected menu header")
	}
	_, tail, _ := strings.Cut(args, "--preview\n")
	preview, _, _ := strings.Cut(tail, "\n")
	rows := readFile(t, "rows")
	checkContains(t, rows, "PID 123", "PID 456")
	t.Setenv("PATH", "/usr/bin:/bin")
	for row := range strings.Lines(rows) {
		if !strings.HasPrefix(row, "cd ") || !strings.Contains(row, "PID 456") {
			continue
		}
		_, details, _ := strings.Cut(row, "\t")
		command := strings.ReplaceAll(preview, "{2..}", `"$1"`)
		out := runCmd(t, 0, "", "sh", "-c", command, "sh", details).out
		checkContains(t, out, home+"/two")
		if strings.Contains(out, home+"/one") {
			t.Errorf("another listener in preview: %q", out)
		}
		return
	}
	t.Fatal("no directory choice for PID 456")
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
