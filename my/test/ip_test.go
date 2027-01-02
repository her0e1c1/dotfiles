package cli_test

import (
	"encoding/json"
	"fmt"
	"net"
	"strings"
	"testing"

	"github.com/google/go-cmp/cmp"
)

const (
	testPublicIP = "203.0.113.7"
	ipifyRequest = "-fsS --max-time 5 https://api.ipify.org\n"
	selfRequest  = "-fsS --max-time 5 -4 https://ipinfo.io/json\n"
	ipDetails    = `{"ip":"203.0.113.7","hostname":"host.example","country":"JP","region":"Tokyo",
"city":"Shinjuku","org":"AS64500 Example","timezone":"Asia/Tokyo","extra":{"code":42}}`
)

func setupIP(t *testing.T) {
	t.Helper()
	setupCLI(t)
	t.Setenv("info", ipDetails)
	stub(t, "curl", `echo "$*" >>lookups
if [[ $* == *ipify.org ]]; then
  printf %s "${reply-203.0.113.7}"
  exit "${result-0}"
fi
printf %s "$info"
exit "${info_status-0}"`)
}

func ipJSON(t *testing.T, data string) map[string]any {
	t.Helper()
	var info map[string]any
	if err := json.Unmarshal([]byte(data), &info); err != nil {
		t.Fatalf("IP info %q: %v", data, err)
	}
	return info
}

func checkLocalIP(t *testing.T) (string, int) {
	t.Helper()
	var dialer net.Dialer
	if conn, err := dialer.DialContext(t.Context(), "udp4", "192.0.2.1:80"); err == nil {
		local, _, err := net.SplitHostPort(conn.LocalAddr().String())
		if closeErr := conn.Close(); err != nil || closeErr != nil {
			t.Fatalf("source address: %v, close: %v", err, closeErr)
		}
		checkEqual(t, runCLI(t, 0, "", "info", "ip", "local").out, local+"\n")
		return local, 0
	}
	checkContains(t, runCLI(t, 1, "", "info", "ip", "local").err, "my info ip local:")
	return "unavailable", 1
}

func TestCurrentIP(t *testing.T) {
	setupIP(t)
	local, status := checkLocalIP(t)
	want := ipJSON(t, ipDetails)
	want["local_ip"] = nil
	if status == 0 {
		want["local_ip"] = local
	}
	checkAbsent(t, "lookups")
	checkEqual(t, runCLI(t, status, "", "info", "ip").out, "Local:     "+local+`
Global:    203.0.113.7
Hostname:  host.example
Country:   JP
Region:    Tokyo
City:      Shinjuku
Org:       AS64500 Example
Timezone:  Asia/Tokyo
`)
	checkEqual(t, readFile(t, "lookups"), selfRequest)
	if diff := cmp.Diff(want, ipJSON(t, runCLI(t, status, "", "info", "ip", "--json").out)); diff != "" {
		t.Fatal(diff)
	}
}

func TestIPFallback(t *testing.T) {
	setupIP(t)
	local, _ := checkLocalIP(t)
	for _, tc := range []struct {
		result, text string
		ip           any
	}{
		{"0", testPublicIP, testPublicIP},
		{"28", "unavailable", nil},
	} {
		t.Setenv("info_status", "28")
		t.Setenv("result", tc.result)
		checkEqual(t, runCLI(t, 1, "", "info", "ip").out, fmt.Sprintf("Local:     %s\nGlobal:    %s\n", local, tc.text))
		checkEqual(t, readFile(t, "lookups"), selfRequest+ipifyRequest)
		t.Setenv("info_status", "0")
		t.Setenv("info", `{"ip":"invalid"}`)
		got := ipJSON(t, runCLI(t, 1, "", "info", "ip", "--json").out)
		_, hasLocal := got["local_ip"]
		if ip, ok := got["ip"]; !ok || ip != tc.ip || !hasLocal {
			t.Errorf("incomplete fallback: %v", got)
		}
		writeFile(t, "lookups", "")
	}
}

func TestExplicitIP(t *testing.T) {
	setupIP(t)
	for _, tc := range []struct{ ip, data, text string }{
		{"198.51.100.9", `{"ip":"198.51.100.9","city":"","country":"JP"}`, "IP:        198.51.100.9\nCountry:   JP\n"},
		{"2001:db8::1", `{"ip":"2001:db8::1","extra":{"code":42}}`, "IP:        2001:db8::1\n"},
		{
			testPublicIP, `{"ip":"203.0.113.7","org":"Example\n\u001b[2J"}`,
			"IP:        203.0.113.7\n" + `Org:       "Example\n\x1b[2J"` + "\n",
		},
	} {
		t.Setenv("info", tc.data)
		writeFile(t, "lookups", "")
		checkEqual(t, runCLI(t, 0, "", "info", "ip", tc.ip).out, tc.text)
		checkEqual(t, readFile(t, "lookups"), "-fsS --max-time 5 https://ipinfo.io/"+tc.ip+"/json\n")
		if diff := cmp.Diff(ipJSON(t, tc.data), ipJSON(t, runCLI(t, 0, "", "info", "ip", tc.ip, "--json").out)); diff != "" {
			t.Fatal(diff)
		}
	}
}

func TestIPLookupFailure(t *testing.T) {
	setupIP(t)
	for _, args := range [][]string{{"other"}, {"fe80::1%en0"}, {testPublicIP, "203.0.113.8"}, {"local", "global"}} {
		runCLI(t, 2, "", append([]string{"info", "ip"}, args...)...)
	}
	checkAbsent(t, "lookups")
	for _, invalid := range []string{"not json", "{}", `{"ip":"203.0.113.8"}`} {
		t.Setenv("info", invalid)
		result := runCLI(t, 1, "", "info", "ip", testPublicIP)
		checkEqual(t, result.out, "")
		checkContains(t, result.err, "my info ip:")
	}
	t.Setenv("info_status", "28")
	checkEqual(t, runCLI(t, 28, "", "info", "ip", "--json", testPublicIP).out, "")
	if strings.Contains(readFile(t, "lookups"), "ipify") {
		t.Fatal("fell back to ipify for explicit IP")
	}
}

func TestGlobalIP(t *testing.T) {
	setupIP(t)
	checkEqual(t, runCLI(t, 0, "", "info", "ip", "global").out, testPublicIP+"\n")
	checkWriteFailure(t, "", 1, "info", "ip", "global")
	checkEqual(t, readFile(t, "lookups"), ipifyRequest+ipifyRequest)
	for _, invalid := range []string{"999.1.1.1", "::ffff:203.0.113.7", "1.02.3.4"} {
		t.Setenv("reply", invalid)
		checkContains(t, runCLI(t, 1, "", "info", "ip", "global").err, "invalid IPv4 address")
	}
	t.Setenv("result", "28")
	checkEqual(t, runCLI(t, 28, "", "info", "ip", "global").out, "")
}
