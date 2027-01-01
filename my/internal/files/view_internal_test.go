package files

import (
	"context"
	"errors"
	"os"
	"slices"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/picker"
)

type cancelPicker struct {
	rows []string
	menu *picker.Menu
}

func (p *cancelPicker) One(_ context.Context, rows []string, menu *picker.Menu) (string, error) {
	p.rows, p.menu = rows, menu
	return "", context.Canceled
}

func TestViewUsesInjectedPicker(t *testing.T) {
	t.Chdir(t.TempDir())
	if err := os.WriteFile("index.html", nil, 0o600); err != nil {
		t.Fatal(err)
	}
	fake := &cancelPicker{}
	cmd := viewCommand(fake)
	cmd.SetArgs([]string{})
	cmd.SilenceUsage, cmd.SilenceErrors = true, true
	if err := cmd.ExecuteContext(t.Context()); !errors.Is(err, context.Canceled) {
		t.Fatalf("view returned %v, want picker cancellation", err)
	}
	if !slices.Equal(fake.rows, []string{"index.html"}) || fake.menu.Prompt != "View" || !fake.menu.AutoSelect {
		t.Fatalf("unexpected rows %q or menu %+v", fake.rows, fake.menu)
	}
}
