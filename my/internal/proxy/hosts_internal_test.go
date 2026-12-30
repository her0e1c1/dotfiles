package proxy

import (
	"testing"

	"github.com/google/go-cmp/cmp"
)

func TestProxyHosts(t *testing.T) {
	const config = `# Host unused
  Host first second # ignore these
    HostName actual.example
  hOsT = "third" 'fourth' first
HOST=second fifth
Host * *.example !excluded server? "-option" "two words"
Match host private
Include config.d/*
`
	want := []string{"first", "second", "third", "fourth", "fifth"}
	if diff := cmp.Diff(want, parseHosts(config)); diff != "" {
		t.Errorf("parseHosts() mismatch (-want +got):\n%s", diff)
	}
}
