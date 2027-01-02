package replace

import (
	"os"
	"path/filepath"
	"testing"

	"github.com/bmatcuk/doublestar/v4"
)

func TestReplacementPattern(t *testing.T) {
	for _, tc := range []struct {
		pattern, path string
		want          bool
	}{
		{"README.md", "README.md", true},
		{"README.md", "sub/README.md", false},
		{"*.go", "main.go", true},
		{"*.go", "sub/main.go", true},
		{"./*.go", "sub/main.go", false},
		{"src/*.ts", "src/lib/app.ts", false},
		{"src/**/*.ts", "src/app.ts", true},
		{"src/**/*.ts", "src/lib/app.ts", true},
		{"src/**/*.ts", "other/src/app.ts", false},
	} {
		if got := doublestar.MatchUnvalidated(replacementPattern(tc.pattern), tc.path); got != tc.want {
			t.Errorf("%q matched %q = %v, want %v", tc.pattern, tc.path, got, tc.want)
		}
	}
}

func TestReplacementRejectsStalePreview(t *testing.T) {
	dir := t.TempDir()
	changes := make([]replacement, 0, 2)
	for _, name := range []string{"first", "second"} {
		path := filepath.Join(dir, name)
		if err := os.WriteFile(path, []byte(name), 0o600); err != nil {
			t.Fatal(err)
		}
		changes = append(changes, replacement{path, []byte(name), "new"})
	}
	if err := os.WriteFile(changes[1].path, []byte("edited"), 0o600); err != nil {
		t.Fatal(err)
	}
	if err := applyReplacements(changes); err == nil {
		t.Fatal("applied a stale preview")
	}
	for i, want := range []string{"first", "edited"} {
		if got, err := os.ReadFile(changes[i].path); err != nil || string(got) != want {
			t.Fatalf("read after rejected edit = %q, %v, want %q", got, err, want)
		}
	}
}
