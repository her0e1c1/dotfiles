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
	request picker.Request
}

func (p *cancelPicker) Select(_ context.Context, req picker.Request) (picker.Selection, error) {
	p.request = req
	return picker.Selection{}, context.Canceled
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
	req := fake.request
	if req.Multi || !slices.Equal(req.Rows, []string{"index.html"}) || req.Menu.Prompt != "View" || !req.Menu.AutoSelect {
		t.Fatalf("unexpected selection request: %+v, menu %+v", req, req.Menu)
	}
}
