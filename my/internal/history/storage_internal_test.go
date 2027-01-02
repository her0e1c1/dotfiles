package history

import (
	"io"
	"os"
	"path/filepath"
	"slices"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
)

func TestHistoryKeysNewestFirst(t *testing.T) {
	path := filepath.Join(t.TempDir(), "history")
	if err := os.WriteFile(path, []byte("one\ntwo\none\nthree\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	for _, tc := range []struct {
		commands bool
		want     []string
	}{
		{true, []string{"three", "one", "two"}},
		{false, []string{"one", "two", "three"}},
	} {
		h, err := readHistory(path, tc.commands, false)
		if err != nil {
			t.Fatal(err)
		}
		if got := h.Keys(); !slices.Equal(got, tc.want) {
			t.Errorf("keys() with commands=%t got %q, want %q", tc.commands, got, tc.want)
		}
	}
}

func TestRewriteKeepsLinesAppendedToTheReplacedFile(t *testing.T) {
	path := filepath.Join(t.TempDir(), "history")
	if err := os.WriteFile(path, []byte("ls\ncd\nls\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	replaced := openForTest(t, path, os.O_RDONLY)
	writer := openForTest(t, path, os.O_WRONLY|os.O_APPEND)
	if _, err := io.ReadAll(replaced); err != nil {
		t.Fatal(err)
	}
	if err := fsutil.ReplaceFile(path, "cd\nls\n", nil, 0o600); err != nil {
		t.Fatal(err)
	}
	if _, err := writer.WriteString("echo late\n"); err != nil {
		t.Fatal(err)
	}
	if err := appendLateWrites(path, replaced); err != nil {
		t.Fatal(err)
	}
	if got, err := os.ReadFile(path); err != nil || string(got) != "cd\nls\necho late\n" {
		t.Errorf("history = %q, %v, want the late line after the rewrite", got, err)
	}
}

func openForTest(t *testing.T, path string, flag int) *os.File {
	t.Helper()
	file, err := os.OpenFile(filepath.Clean(path), flag, 0)
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() {
		if err := file.Close(); err != nil {
			t.Error(err)
		}
	})
	return file
}
