package files

import (
	"errors"
	"strconv"
	"strings"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/picker"
)

func TestGrepLocation(t *testing.T) {
	path, line, err := grepLocation("./a:b c\x00123:match:with:colons\n")
	if err != nil || path != "./a:b c" || line != "123" {
		t.Fatalf("got %q, %q, %v", path, line, err)
	}
	for _, row := range []string{"", "file:12:match", "\x001:match", "file\x001", "file\x000:", "file\x00quit:"} {
		if _, _, err := grepLocation(row); !errors.Is(err, picker.ErrSelection) {
			t.Errorf("grepLocation(%q) returned %v", row, err)
		}
	}
}

func FuzzGrepLocation(f *testing.F) {
	f.Add("./a:b c", 123, "match:with:colons\n")
	f.Add("日本語", 1, "\x00:")
	f.Add("", 1, "match")
	f.Add("file", 0, "")
	f.Fuzz(func(t *testing.T, path string, number int, match string) {
		if strings.Contains(path, "\x00") {
			t.Skip()
		}
		line := strconv.Itoa(number)
		row := path + "\x00" + line + ":" + match
		gotPath, gotLine, err := grepLocation(row)
		if path == "" || number < 1 {
			if !errors.Is(err, picker.ErrSelection) {
				t.Fatalf("grepLocation(%q) returned %v, want a selection error", row, err)
			}
			return
		}
		if err != nil || gotPath != path || gotLine != line {
			t.Fatalf("grepLocation(%q) = %q, %q, %v, want %q, %q, nil", row, gotPath, gotLine, err, path, line)
		}
	})
}
