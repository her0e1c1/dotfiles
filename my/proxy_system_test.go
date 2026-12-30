package main

import (
	"bufio"
	"fmt"
	"io"
	"os"
	"strings"
	"testing"
)

func TestParseSystemProxy(t *testing.T) {
	const format = "Enabled: %s\nServer: %s\nPort: %s\nAuthenticated Proxy Enabled: %s"
	for _, tc := range []struct {
		enabled, server, port string
		want                  systemProxy
	}{
		{"Yes", "proxy.example", "1080", systemProxy{true, "proxy.example", "1080"}},
		{"No", "::1", "65535", systemProxy{false, "::1", "65535"}},
		{"No", "", "0", systemProxy{false, "", "0"}},
	} {
		saved := fmt.Sprintf(format, tc.enabled, tc.server, tc.port, "0")
		got, err := parseSystemProxy(saved)
		if got != tc.want || err != nil {
			t.Errorf("parseSystemProxy(%q) = %+v, %v, want %+v", saved, got, err, tc.want)
		}
	}
	for _, saved := range []string{
		fmt.Sprintf(format, "Yes", "", "0", "0"),
		fmt.Sprintf(format, "Yes", "", "1080", "0"),
		fmt.Sprintf(format, "No", "proxy.example", "0", "0"),
		fmt.Sprintf(format, "Yes", "proxy.example", "65536", "0"),
		fmt.Sprintf(format, "Unknown", "proxy.example", "1080", "0"),
		fmt.Sprintf(format, "No", "proxy.example", "1080", "1"),
		fmt.Sprintf(format, "Yes", "proxy.example", "1080", "0\nextra"),
	} {
		if _, err := parseSystemProxy(saved); err == nil {
			t.Errorf("parseSystemProxy accepted %q", saved)
		}
	}
}

func TestSystemProxyUsesTunnel(t *testing.T) {
	for p, want := range map[systemProxy]bool{
		{true, "127.0.0.1", "9999"}:     true,
		{true, "localhost", "9999"}:     true,
		{false, "127.0.0.1", "9999"}:    false,
		{true, "127.0.0.1", "1080"}:     false,
		{true, "proxy.example", "9999"}: false,
	} {
		if got := p.usesTunnel("9999"); got != want {
			t.Errorf("%+v.usesTunnel(9999) = %v, want %v", p, got, want)
		}
	}
}

func proxySettings(enabled, server, port string) string {
	return fmt.Sprintf("Enabled: %s\nServer: %s\nPort: %s\nAuthenticated Proxy Enabled: 0\n", enabled, server, port)
}

func setupSystemProxy(t *testing.T) {
	t.Helper()
	setupCLI(t)
	writeFile(t, "saved", proxySettings("Yes", "proxy.example", "1080"))
	stub(t, "ssh", proxySSH+`for ((i=0; i<500; i++)); do
  [[ ! -e release ]] || exit "${after_ready:-0}"
  sleep 0.01
done
exit 99`)
	stub(t, "networksetup", `[[ $1 == -getsocksfirewallproxy && $2 == "${service:-Wi-Fi}" ]] || exit 99
cat saved`)
	stub(t, "sudo", `[[ $1 == networksetup && $3 == "${service:-Wi-Fi}" ]] || exit 99
echo "$2 $3 $4${5:+ $5}" >>changes
[[ $4 != "$fail" ]] || exit 6
if [[ $2 == -setsocksfirewallproxy ]]; then
  printf 'Enabled: Yes\nServer: %s\nPort: %s\nAuthenticated Proxy Enabled: 0\n' "$4" "$5" >saved
else
  sed '1s/Yes/No/' saved >disabled && mv disabled saved
fi
if [[ $4 == 127.0.0.1 && -n $partial ]]; then
  [[ $partial != signal ]] || { kill -TERM "$PPID"; exec sleep 3; }
  exit 7
fi`)
}

func serveProxy(t *testing.T, status int, active func(*os.Process), args ...string) string {
	t.Helper()
	cmd := myCommand(t.Context(), "proxy", "bastion", "--system")
	cmd.Args = append(cmd.Args, args...)
	pipe, err := cmd.StderrPipe()
	if err != nil {
		t.Fatal(err)
	}
	if err = cmd.Start(); err != nil {
		t.Fatal(err)
	}
	log := bufio.NewReader(pipe)
	line, err := log.ReadString('\n')
	if err != nil || !strings.Contains(line, "Ctrl-C to stop") {
		t.Errorf("tunnel did not start: %s, %v", line, err)
	} else if active != nil {
		active(cmd.Process)
	}
	writeFile(t, "release", "")
	messages, err := io.ReadAll(log)
	if err != nil {
		t.Error(err)
	}
	if err = cmd.Wait(); cmd.ProcessState.ExitCode() != status {
		t.Errorf("expected exit %d: %v\n%s", status, err, messages)
	}
	if err = os.Remove("release"); err != nil {
		t.Fatal(err)
	}
	return string(messages)
}

func TestSystemProxyRestoration(t *testing.T) {
	setupSystemProxy(t)
	t.Setenv("before_ready", "255")
	runCLI(t, 255, "", "proxy", "bastion", "--system")
	checkAbsent(t, "changes")
	t.Setenv("before_ready", "")
	t.Setenv("after_ready", "255")
	serveProxy(t, 255, nil)
	checkEqual(t, readFile(t, "changes"), `-setsocksfirewallproxy Wi-Fi 127.0.0.1 9999
-setsocksfirewallproxy Wi-Fi proxy.example 1080
`)
	t.Setenv("after_ready", "0")
	t.Setenv("service", "USB LAN")
	writeFile(t, "saved", proxySettings("No", "proxy.example", "1080"))
	writeFile(t, "changes", "")
	serveProxy(t, 0, nil, "--service", "USB LAN", "--port", "8123")
	checkEqual(t, readFile(t, "changes"), `-setsocksfirewallproxy USB LAN 127.0.0.1 8123
-setsocksfirewallproxy USB LAN proxy.example 1080
-setsocksfirewallproxystate USB LAN off
`)
}

func TestSystemProxyInterrupt(t *testing.T) {
	setupSystemProxy(t)
	stub(t, "ssh", proxySSH+"exec sleep 5")
	writeFile(t, "saved", proxySettings("No", "", "0"))
	serveProxy(t, 130, func(process *os.Process) {
		if err := process.Signal(os.Interrupt); err != nil {
			t.Error(err)
		}
	})
	checkEqual(t, readFile(t, "changes"), `-setsocksfirewallproxy Wi-Fi 127.0.0.1 9999
-setsocksfirewallproxystate Wi-Fi off
`)
}

func TestSystemProxyFailure(t *testing.T) {
	setupSystemProxy(t)
	for partial, exit := range map[string]int{"1": 7, "signal": 143} {
		t.Setenv("partial", partial)
		writeFile(t, "changes", "")
		runCLI(t, exit, "", "proxy", "bastion", "--system")
		checkContains(t, readFile(t, "changes"), "-setsocksfirewallproxy Wi-Fi proxy.example 1080\n")
	}
	t.Setenv("partial", "")
	for failure, saved := range map[string]string{
		"proxy.example": proxySettings("Yes", "proxy.example", "1080"),
		"off":           proxySettings("No", "", "0"),
	} {
		t.Setenv("fail", failure)
		writeFile(t, "saved", saved)
		checkContains(t, serveProxy(t, 6, nil), "cannot restore", saved)
	}
}

func TestSystemProxyServiceLock(t *testing.T) {
	setupSystemProxy(t)
	writeFile(t, "saved", proxySettings("No", "", "0"))
	serveProxy(t, 0, func(_ *os.Process) {
		checkEqual(t, readFile(t, "saved"), proxySettings("Yes", "127.0.0.1", "9999"))
		checkContains(t, runCLI(t, 1, "", "proxy", "bastion", "--system", "--port", "1080").err, "already", "Wi-Fi")
		checkEqual(t, readFile(t, "changes"), "-setsocksfirewallproxy Wi-Fi 127.0.0.1 9999\n")
		t.Run("independent service", func(t *testing.T) {
			t.Chdir(t.TempDir())
			old := proxySettings("Yes", "other.example", "8080")
			writeFile(t, "saved", old)
			t.Setenv("service", "Ethernet")
			serveProxy(t, 0, nil, "--service", "Ethernet", "--port", "1080")
			checkEqual(t, readFile(t, "saved"), old)
		})
	})
	checkEqual(t, readFile(t, "saved"), proxySettings("No", "127.0.0.1", "9999"))
	serveProxy(t, 0, nil, "--port", "1080")
	checkEqual(t, readFile(t, "saved"), proxySettings("No", "127.0.0.1", "9999"))
}

func TestSystemProxyKeepsNewerSettings(t *testing.T) {
	setupSystemProxy(t)
	for _, saved := range []string{
		"Error", proxySettings("Yes", "localhost", "9999"), proxySettings("Yes", "127.0.0.1", "9999"),
		strings.Replace(proxySettings("No", "proxy.example", "1080"), "Enabled: 0", "Enabled: 1", 1),
	} {
		writeFile(t, "saved", saved)
		runCLI(t, 1, "", "proxy", "bastion", "--system")
		checkAbsent(t, "changes")
	}
	writeFile(t, "saved", proxySettings("Yes", "proxy.example", "1080"))
	manual := proxySettings("Yes", "manual.example", "3128")
	log := serveProxy(t, 0, func(_ *os.Process) { writeFile(t, "saved", manual) })
	checkContains(t, log, "changed")
	checkEqual(t, readFile(t, "saved"), manual)
	checkEqual(t, readFile(t, "changes"), "-setsocksfirewallproxy Wi-Fi 127.0.0.1 9999\n")
}
