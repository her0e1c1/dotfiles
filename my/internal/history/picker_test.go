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
	requests []picker.Request
}

func (p *recordingPicker) Select(_ context.Context, req picker.Request) (picker.Selection, error) {
	p.requests = append(p.requests, req)
	return picker.Selection{}, context.Canceled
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
	if len(fake.requests) != 2 {
		t.Fatalf("got %d requests", len(fake.requests))
	}
	for _, req := range fake.requests {
		if !req.Multi || req.Menu.Query != "git" || !slices.Equal(req.Rows, []string{"git log", "git status"}) {
			t.Fatalf("unexpected selection request: %+v, menu %+v", req, req.Menu)
		}
	}
}
