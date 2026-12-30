package history

import (
	"os"
	"path/filepath"
	"testing"
)

func TestForgetPathsPreservesUnselectedEntries(t *testing.T) {
	path := filepath.Join(t.TempDir(), "session")
	const saved = "/work\n/work/linked\n/work\n/work tree\n/other"
	if err := os.WriteFile(path, []byte(saved), 0o600); err != nil {
		t.Fatal(err)
	}
	if err := ForgetPaths(path, []string{"/work", "/work tree"}); err != nil {
		t.Fatal(err)
	}
	const want = "/work/linked\n/other"
	if got, err := os.ReadFile(path); err != nil || string(got) != want {
		t.Errorf("saved paths = %q, %v, want %q", got, err, want)
	}
}
