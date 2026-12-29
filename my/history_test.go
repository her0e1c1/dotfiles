package main

import (
	"errors"
	"os"
	"slices"
	"strings"
	"testing"
)

func TestLiveCommands(t *testing.T) {
	got := liveCommands("   98  echo 日本語\n   99* git status\n  100  42 items\n  101  echo 日本語\n")
	want := []string{"echo 日本語", "42 items", "git status"}
	if !slices.Equal(got, want) {
		t.Fatalf("got %q, want %q", got, want)
	}
}

func TestHistoryPurgeAfterConcurrentWrite(t *testing.T) {
	const original = "plain\n#1\necho one\necho two\n"
	const path = "commands"
	t.Chdir(t.TempDir())
	t.Setenv("HISTFILE", path)
	if err := os.WriteFile(path, []byte(original), 0o600); err != nil {
		t.Fatal(err)
	}
	files, preview, err := historyPurgeTargets([]history{bashCommands})
	if err != nil || len(files) != 1 || !strings.Contains(preview, "2 entries") {
		t.Fatalf("preview = %q, %v", preview, err)
	}
	for _, test := range []struct {
		name, changed, want string
		err                 error
	}{
		{"appended", original + "#2\nnew\n", "#2\nnew\n", nil},
		{"edited", "replacement\n", "replacement\n", errChanged},
	} {
		t.Run(test.name, func(t *testing.T) {
			if err := os.WriteFile(path, []byte(test.changed), 0o600); err != nil {
				t.Fatal(err)
			}
			if err := files[0].rewrite(""); !errors.Is(err, test.err) {
				t.Errorf("purge = %v, want %v", err, test.err)
			}
			if got, err := os.ReadFile(path); err != nil || string(got) != test.want {
				t.Errorf("history = %q, %v, want %q", got, err, test.want)
			}
		})
	}
}
