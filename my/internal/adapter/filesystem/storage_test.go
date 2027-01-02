package filesystem_test

import (
	"os"
	"path/filepath"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/filesystem"
)

func TestReplaceFileCleansUpAfterConcurrentEdit(t *testing.T) {
	dir := t.TempDir()
	path := filepath.Join(dir, "history")
	if err := os.WriteFile(path, []byte("edited"), 0o600); err != nil {
		t.Fatal(err)
	}
	if err := filesystem.ReplaceFile(path, "new", []byte("original"), 0o600); err == nil {
		t.Fatal("replaced an edited file")
	}
	if data, err := os.ReadFile(path); err != nil || string(data) != "edited" {
		t.Fatalf("read after concurrent edit = %q, %v", data, err)
	}
	if files, err := os.ReadDir(dir); err != nil || len(files) != 1 {
		t.Errorf("files after concurrent edit = %v, %v", files, err)
	}
}
