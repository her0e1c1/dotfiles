package main

import (
	"errors"
	"testing"
)

func TestNavigationSelection(t *testing.T) {
	rows := []string{"[branch]\tfix", "[file]\t/tmp/a\tproject"}
	for _, test := range []struct {
		key, row      string
		index         int
		copyRequested bool
	}{
		{"", rows[0], 0, false},
		{"", rows[1], 1, false},
		{"ctrl-y", rows[0], 0, true},
		{"ctrl-y", rows[1], 1, true},
	} {
		index, copyRequested, err := navigationSelection(rows, []string{test.key, test.row})
		if err != nil || index != test.index || copyRequested != test.copyRequested {
			t.Errorf("navigationSelection(%q, %q) = %d, %v, %v", test.key, test.row, index, copyRequested, err)
		}
	}
	for _, result := range [][]string{
		{},
		{rows[0]},
		{"", rows[0], rows[1]},
		{"ctrl-x", rows[1]},
		{"ctrl-y", "[branch]\tother"},
		{"", "[file]\t/tmp/a"},
	} {
		if _, _, err := navigationSelection(rows, result); !errors.Is(err, errSelection) {
			t.Errorf("navigationSelection(%q) returned %v, want errSelection", result, err)
		}
	}
}
