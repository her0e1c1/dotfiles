package main

import (
	"slices"
	"strings"
	"testing"
)

func TestTmuxFields(t *testing.T) {
	const line = "$2:@10.%42\tname:2.1\t50%25\tsh\t/tmp/one%09two%0A%2509"
	want := []string{"$2:@10.%42", "name:2.1", "50%", "sh", "/tmp/one\ttwo\n%09"}
	fields, err := tmuxFields(line, len(want))
	if err != nil || !slices.Equal(fields, want) {
		t.Fatalf("tmuxFields = %q, %v, want %q", fields, err, want)
	}
	for _, invalid := range []string{"", "\tname", "$2\tbad%", "$2\tbad\tfield"} {
		if _, err := tmuxFields(invalid, 2); err == nil {
			t.Errorf("accepted invalid tmux output %q", invalid)
		}
	}
}

func TestPaneRow(t *testing.T) {
	pane := tmuxPane{
		target: "$0:@1.%42", location: "work:2.1", window: "test", command: "nvim", path: "/repo/pr-5\n\x1b",
		project: goProject{main: "/repos/shop"},
	}
	got := strings.Join(strings.Fields(pane.row()), " ")
	if got != `shop (detached) nvim work:2.1 test /repo/pr-5\n\x1b` {
		t.Errorf("row = %q", got)
	}
}
