package history

import (
	"errors"
	"os"
	"testing"
)

func TestHistoryPurgeAfterConcurrentWrite(t *testing.T) {
	const original = "plain\n#1\necho one\necho two\n"
	const path = "commands"
	t.Chdir(t.TempDir())
	t.Setenv("HISTFILE", path)
	if err := os.WriteFile(path, []byte(original), 0o600); err != nil {
		t.Fatal(err)
	}
	clearing, err := BashHistory{}.Clear()
	if err != nil || clearing.Count != 2 {
		t.Fatalf("clearing = %d entries, %v", clearing.Count, err)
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
			if err := clearing.Apply(); !errors.Is(err, test.err) {
				t.Errorf("purge = %v, want %v", err, test.err)
			}
			if got, err := os.ReadFile(path); err != nil || string(got) != test.want {
				t.Errorf("history = %q, %v, want %q", got, err, test.want)
			}
		})
	}
}
