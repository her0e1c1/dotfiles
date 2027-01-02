package cli_test

import (
	"errors"
	"strconv"
	"strings"
	"syscall"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
)

const proxySSH = `echo $$ >ssh.pid
printf '%s\n' "$@" >ssh.args
[[ -z $before_ready ]] || exit "$before_ready"
echo ready
`

func TestProxyHostAndPort(t *testing.T) {
	setupCLI(t)
	stub(t, "ssh", proxySSH)
	stubPicker(t)
	writeFile(t, ".ssh/config", "Host other bastion\nHost * !excluded\nHost bastion\n")
	runCLI(t, 130, "", "proxy")
	checkAbsent(t, "ssh.pid")
	checkEqual(t, readFile(t, "candidates"), "other\nbastion\n")
	writeFile(t, "selection", "bastion\n")
	runCLI(t, 0, "", "proxy", "--port", "1080")
	checkContains(t, readFile(t, "ssh.args"), "-D\n127.0.0.1:1080\n--\nbastion\n")
	res := runCLI(t, 0, "", "proxy", "user@bastion")
	checkEqual(t, res.out, "")
	checkContains(t, res.err, "socks5h://127.0.0.1:9999 via user@bastion")
	checkContains(t, readFile(t, "ssh.args"), "-nNT\n", "ExitOnForwardFailure=yes", "PermitLocalCommand=yes",
		"LocalCommand=echo ready", "-D\n127.0.0.1:9999\n--\nuser@bastion\n")
}

func TestProxyArguments(t *testing.T) {
	setupCLI(t)
	stub(t, "ssh", proxySSH)
	for _, args := range [][]string{
		{"one", "two"},
		{"bastion", "--"},
		{"bastion", "--system", "--", "true"},
		{"bastion", "--service", "Ethernet"},
		{"bastion", "--system", "--service", ""},
	} {
		runCLI(t, 2, "", append([]string{"proxy"}, args...)...)
	}
	for _, port := range []string{"", "0", "08", "-1", "65536", "remote:42"} {
		runCLI(t, 2, "", "proxy", "bastion", "--port", port)
	}
	checkAbsent(t, "ssh.pid")
}

func checkStopped(t *testing.T, file string) {
	t.Helper()
	pid, err := strconv.Atoi(strings.TrimSpace(readFile(t, file)))
	if err != nil || pid <= 0 {
		t.Fatalf("invalid PID in %s", file)
	}
	if !errors.Is(syscall.Kill(pid, 0), syscall.ESRCH) {
		t.Errorf("%s process %d still running", file, pid)
	}
}

func TestProxyChild(t *testing.T) {
	setupCLI(t)
	stub(t, "ssh", proxySSH+"exec sleep 5")
	stub(t, "client", `kill -0 "$(<ssh.pid)" || exit 7
printf '%s\n' "$ALL_PROXY" "$all_proxy" "$HTTP_PROXY" "$http_proxy" "$HTTPS_PROXY" "$https_proxy" >proxy.env
printf '%s\n' "$NO_PROXY" "$no_proxy" "$@"
echo diagnostic >&2
exit 42`)
	for _, key := range []string{"ALL_PROXY", "http_proxy", "HTTPS_PROXY", "NO_PROXY", "no_proxy"} {
		t.Setenv(key, "old")
	}
	result := runCLI(t, 42, "", "proxy", "bastion", "--", "client", "--port", "two words")
	checkEqual(t, result.out, "\n\n--port\ntwo words\n")
	checkEqual(t, result.err, "diagnostic\n")
	_, tail, _ := strings.Cut(readFile(t, "ssh.args"), "-D\n127.0.0.1:")
	port, _, _ := strings.Cut(tail, "\n")
	if _, err := tcp.ParsePort(port); err != nil {
		t.Fatalf("invalid dynamic port: %q", port)
	}
	checkEqual(t, readFile(t, "proxy.env"), strings.Repeat("socks5h://127.0.0.1:"+port+"\n", 6))
	checkStopped(t, "ssh.pid")
	stub(t, "curl", `echo "$https_proxy" >url; echo 203.0.113.7`)
	checkEqual(t, runCLI(t, 0, "", "proxy", "bastion", "--port", "4321", "--", "my", "info", "ip", "global").out,
		"203.0.113.7\n")
	checkEqual(t, readFile(t, "url"), "socks5h://127.0.0.1:4321\n")
	checkStopped(t, "ssh.pid")
}

func TestProxyReadiness(t *testing.T) {
	setupCLI(t)
	stub(t, "ssh", proxySSH+"exec sleep 5")
	for exit, want := range map[int]int{0: 1, 255: 255} {
		t.Setenv("before_ready", strconv.Itoa(exit))
		runCLI(t, want, "", "proxy", "bastion", "--", "touch", "ran")
	}
	checkAbsent(t, "ran")
	t.Setenv("before_ready", "")
	runCLI(t, 1, "", "proxy", "bastion", "--", "./missing")
	checkStopped(t, "ssh.pid")
}

func TestProxyTermination(t *testing.T) {
	setupCLI(t)
	stub(t, "ssh", proxySSH+"exec sleep 5")
	stub(t, "client", `trap 'touch stopped; exit 0' TERM
kill -TERM "$PPID"
for ((i=0; i<100; i++)); do sleep 0.01; done`)
	runCLI(t, 143, "", "proxy", "bastion", "--", "client")
	if !exists(t, "stopped") {
		t.Fatal("child did not handle termination")
	}
	checkStopped(t, "ssh.pid")

	stub(t, "ssh", proxySSH+`for ((i=0; i<300; i++)); do
  [[ ! -e running ]] || exit 255
  sleep 0.01
done
exit 99`)
	stub(t, "client", "echo $$ >running; exec sleep 5")
	runCLI(t, 255, "", "proxy", "bastion", "--", "client")
	checkStopped(t, "running")
}
