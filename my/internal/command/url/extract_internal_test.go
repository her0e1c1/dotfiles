package urlcmd

import (
	"slices"
	"testing"
)

func TestExtractURLs(t *testing.T) {
	for _, tc := range []struct {
		line string
		want []string
	}{
		{"no links here", nil},
		{"file:///etc/hosts javascript:run() ftp://example.com xhttp://bad http:///path https://:8080", nil},
		{"http://bad:port https://bad.example/%ZZ", nil},
		{"[docs](https://example.org/wiki/API_(v2)).", []string{"https://example.org/wiki/API_(v2)"}},
		{"「HTTPS://example.org/日本語?q=a+b%2Fc&x=1#章」", []string{"HTTPS://example.org/日本語?q=a+b%2Fc&x=1#章"}},
		{
			"<http://[::1]> http://localhost:8080?a[]=1, 'https://example.org'",
			[]string{"http://[::1]", "http://localhost:8080?a[]=1", "https://example.org"},
		},
		{"curl \"https://example.org/$(id)?a=b&c=d\"", []string{"https://example.org/$(id)?a=b&c=d"}},
	} {
		if got := extractURLs(tc.line); !slices.Equal(got, tc.want) {
			t.Errorf("extractURLs(%q) = %q, want %q", tc.line, got, tc.want)
		}
	}
}

func TestURLRowsKeepFirstSourceAndProtectFieldBoundaries(t *testing.T) {
	const address = "https://example.org"
	rows, addresses := rowsForURLs([]entry{
		{source: "[tmux] a\tb\nc", address: address, preview: "before\n\ttext\x00\x1b\nafter"},
		{source: "[git] abc1234", address: address, preview: "duplicate"},
	})
	want := []string{"[tmux] a b c\t" + address + "\tbefore\n text  \nafter"}
	if !slices.Equal(rows, want) || !slices.Equal(addresses, []string{address}) {
		t.Errorf("urlRows() = %q, %v", rows, addresses)
	}
}

func TestPaneURLsPreviewNewestLinesFirst(t *testing.T) {
	const (
		oldest = "http://localhost:3000"
		middle = "https://example.org/a https://example.org/b"
		newest = "https://example.org/c"
		source = "[tmux] api:2.0"
	)
	got := paneURLs("api:2.0", oldest+"\nbefore\n"+middle+"\nafter\n"+newest)
	want := []entry{
		{source: source, address: newest, preview: "after\n" + newest},
		{source: source, address: "https://example.org/a", preview: "before\n" + middle + "\nafter"},
		{source: source, address: "https://example.org/b", preview: "before\n" + middle + "\nafter"},
		{source: source, address: oldest, preview: oldest + "\nbefore"},
	}
	if !slices.Equal(got, want) {
		t.Fatalf("paneURLs = %q, want %q", got, want)
	}
}
