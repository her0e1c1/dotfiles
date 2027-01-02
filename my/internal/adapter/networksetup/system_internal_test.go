package networksetup

import (
	"fmt"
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
