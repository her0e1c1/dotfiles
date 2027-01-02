package history

import (
	"io"
	"os"
	"path/filepath"
	"slices"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/filesystem"
)

func TestHistoryEntriesNewestFirst(t *testing.T) {
	home := t.TempDir()
	t.Setenv("HOME", home)
	t.Setenv("HISTFILE", filepath.Join(home, "history"))
	if err := os.WriteFile(filepath.Join(home, "history"), []byte("one\ntwo\none\nthree\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	for _, tc := range []struct {
		history History
		want    []string
	}{
		{BashHistory{}, []string{"three", "one", "two"}},
		{PathList{file: "history", directories: false}, []string{"one", "two", "three"}},
	} {
		got, err := tc.history.Entries()
		if err != nil || !slices.Equal(got, tc.want) {
			t.Errorf("%T.Entries() = %q, %v, want %q", tc.history, got, err, tc.want)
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
	if err := filesystem.ReplaceFile(path, "cd\nls\n", nil, 0o600); err != nil {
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
