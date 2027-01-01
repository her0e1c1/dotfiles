package history_test

import (
	"context"
	"errors"
	"os"
	"slices"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/spf13/cobra"
)

type recordingPicker struct {
	rows    [][]string
	queries []string
}

func (*recordingPicker) One(_ context.Context, _ []string, _ *picker.Menu) (string, error) {
	return "", errors.New("unexpected single selection")
}

func (p *recordingPicker) Many(_ context.Context, rows []string, menu *picker.Menu) ([]string, error) {
	p.rows = append(p.rows, rows)
	p.queries = append(p.queries, menu.Query)
	return nil, context.Canceled
}

func TestHistoryInjectsPickerIntoBothCommands(t *testing.T) {
	t.Chdir(t.TempDir())
	t.Setenv("HISTFILE", "commands")
	t.Setenv("PATH", "")
	if err := os.WriteFile("commands", []byte("git status\ngit log\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	root := &cobra.Command{Use: "my", SilenceErrors: true, SilenceUsage: true}
	fake := &recordingPicker{}
	history.AddCommands(root, fake)
	for _, args := range [][]string{{"history", "command", "rm", "git"}, {"hc", "rm", "git"}} {
		root.SetArgs(args)
		if err := root.ExecuteContext(t.Context()); !errors.Is(err, context.Canceled) {
			t.Fatalf("%v returned %v", args, err)
		}
	}
	if !slices.Equal(fake.queries, []string{"git", "git"}) {
		t.Fatalf("unexpected queries %q", fake.queries)
	}
	for _, rows := range fake.rows {
		if !slices.Equal(rows, []string{"git log", "git status"}) {
			t.Fatalf("unexpected rows %q", rows)
		}
	}
}
