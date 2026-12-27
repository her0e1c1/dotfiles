package main

import (
	"errors"
	"testing"
)

func TestGrepLocation(t *testing.T) {
	path, line, err := grepLocation("./a:b c\x00123:match:with:colons\n")
	if err != nil || path != "./a:b c" || line != "123" {
		t.Fatalf("got %q, %q, %v", path, line, err)
	}
	for _, row := range []string{"", "file:12:match", "\x001:match", "file\x001", "file\x000:", "file\x00quit:"} {
		if _, _, err := grepLocation(row); !errors.Is(err, errSelection) {
			t.Errorf("grepLocation(%q) returned %v", row, err)
		}
	}
}
