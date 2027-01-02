package cli_test

import (
	"context"
	"errors"
	"io"
	"os"
	"slices"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	historycmd "github.com/her0e1c1/dotfiles/my/internal/command/history"
	"github.com/her0e1c1/dotfiles/my/internal/command/open"
	"github.com/spf13/cobra"
)

type pickerCall struct {
	method string
	rows   []string
	menu   *fzf.Menu
}

type recordingPicker struct {
	calls []pickerCall
}

func (p *recordingPicker) One(_ context.Context, rows []string, menu *fzf.Menu) (string, error) {
	p.calls = append(p.calls, pickerCall{method: "One", rows: rows, menu: menu})
	return "", context.Canceled
}

func (p *recordingPicker) Many(_ context.Context, rows []string, menu *fzf.Menu) ([]string, error) {
	p.calls = append(p.calls, pickerCall{method: "Many", rows: rows, menu: menu})
	return nil, context.Canceled
}

func (*recordingPicker) Index(context.Context, []string, *fzf.Menu) (int, error) {
	return -1, errors.New("unexpected Index")
}

func (*recordingPicker) Indices(context.Context, []string, *fzf.Menu) ([]int, error) {
	return nil, errors.New("unexpected Indices")
}

func (*recordingPicker) Choose(context.Context, []string, *fzf.Menu) (fzf.Result, error) {
	return fzf.Result{}, errors.New("unexpected Choose")
}

func (*recordingPicker) Stream(context.Context, io.Reader, *fzf.Menu) (string, error) {
	return "", errors.New("unexpected Stream")
}

func (*recordingPicker) Walk(context.Context, string) ([]string, error) {
	return nil, errors.New("unexpected Walk")
}

func (*recordingPicker) Input(context.Context, string, string, ...fzf.Key) (string, fzf.KeyName, error) {
	return "", "", errors.New("unexpected Input")
}

func TestOpenBrowserUsesInjectedPicker(t *testing.T) {
	t.Chdir(t.TempDir())
	if err := os.WriteFile("index.html", nil, 0o600); err != nil {
		t.Fatal(err)
	}
	fake := &recordingPicker{}
	cmd := &cobra.Command{Use: "my", SilenceErrors: true, SilenceUsage: true}
	cmd.AddCommand(open.Command(fake, shell.New(nil)))
	cmd.SetArgs([]string{"open", "--browser"})
	if err := cmd.ExecuteContext(t.Context()); !errors.Is(err, context.Canceled) {
		t.Fatalf("open --browser returned %v, want picker cancellation", err)
	}
	if len(fake.calls) != 1 {
		t.Fatalf("got %d picker calls, want 1", len(fake.calls))
	}
	call := fake.calls[0]
	if call.method != "One" || !slices.Equal(call.rows, []string{"index.html"}) ||
		call.menu.Prompt != "View" || !call.menu.AutoSelect {
		t.Fatalf("unexpected %s with rows %q and menu %+v", call.method, call.rows, call.menu)
	}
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
	historycmd.AddCommands(root, fake, shell.New(nil))
	commands := [][]string{{"history", "command", "rm", "git"}, {"hc", "rm", "git"}}
	for _, args := range commands {
		root.SetArgs(args)
		if err := root.ExecuteContext(t.Context()); !errors.Is(err, context.Canceled) {
			t.Fatalf("%v returned %v", args, err)
		}
	}
	if len(fake.calls) != len(commands) {
		t.Fatalf("got %d picker calls, want %d", len(fake.calls), len(commands))
	}
	for _, call := range fake.calls {
		if call.method != "Many" || call.menu.Query != "git" || !slices.Equal(call.rows, []string{"git log", "git status"}) {
			t.Fatalf("unexpected %s with rows %q and query %q", call.method, call.rows, call.menu.Query)
		}
	}
}
