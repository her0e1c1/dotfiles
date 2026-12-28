package main

import (
	"errors"
	"testing"
)

func TestDestination(t *testing.T) {
	const path = "/tmp/it's a\tproject $(cmd) "
	rows := []string{"[wt] fix  dirty (2)\t" + path, "[branch]\tfix", "[file]\t" + path}
	for _, test := range []struct {
		key, row, action, want string
	}{
		{"", rows[0], "[wt] fix  dirty (2)", path},
		{"", rows[1], "[branch]", "fix"},
		{"ctrl-y", rows[1], "ctrl-y", "fix"},
		{"ctrl-y", rows[2], "ctrl-y", path},
	} {
		action, got, err := destination(rows, []string{test.key, test.row})
		if err != nil || action != test.action || got != test.want {
			t.Errorf("destination(%q, %q) = %q, %q, %v", test.key, test.row, action, got, err)
		}
	}
	for _, result := range [][]string{
		{}, {rows[0]}, {"", rows[0], rows[1]}, {"ctrl-x", rows[1]}, {"ctrl-y", "[branch]\tother"},
	} {
		if _, _, err := destination(rows, result); !errors.Is(err, errSelection) {
			t.Errorf("destination(%q) returned %v, want errSelection", result, err)
		}
	}
}
