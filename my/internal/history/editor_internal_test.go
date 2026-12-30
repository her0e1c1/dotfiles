package history

import (
	"slices"
	"testing"
)

func TestEditorFileArgs(t *testing.T) {
	for _, test := range []struct {
		path, line string
		want       []string
	}{
		{"notes 1", "", []string{"notes 1"}},
		{"日本語", "12", []string{"日本語", "+12"}},
		{"-R", "3", []string{"./-R", "+3"}},
		{"+quit", "", []string{"./+quit"}},
		{"dir/+quit", "", []string{"dir/+quit"}},
	} {
		if got := editorFileArgs(test.path, test.line); !slices.Equal(got, test.want) {
			t.Errorf("editorFileArgs(%q, %q) = %q, want %q", test.path, test.line, got, test.want)
		}
	}
}
