package picker_test

import (
	"context"
	"errors"
	"slices"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/picker"
)

type fakeSelector struct {
	rows    []string
	multi   bool
	indices []int
	key     string
	err     error
}

func (f *fakeSelector) Select(_ context.Context, rows []string, multi bool) ([]int, string, error) {
	f.rows, f.multi = rows, multi
	return f.indices, f.key, f.err
}

func TestTypedSelection(t *testing.T) {
	type project struct{ name string }
	labels := []string{"display A", "display B"}
	projects := []project{{"a"}, {"b"}}
	items := picker.Rows(labels, projects)
	menu := &fakeSelector{indices: []int{1}}
	got, err := picker.One(t.Context(), items, menu)
	if err != nil || got != projects[1] || menu.multi || !slices.Equal(menu.rows, labels) {
		t.Fatalf("One = %v, %v, menu = %+v", got, err, menu)
	}
	menu.indices = []int{1, 0}
	many, err := picker.Many(t.Context(), items, menu)
	if err != nil || !menu.multi || !slices.Equal(many, []project{projects[1], projects[0]}) {
		t.Fatalf("Many = %v, %v, menu = %+v", many, err, menu)
	}
}

func TestCopySelection(t *testing.T) {
	items := picker.Strings([]string{"a", "b"})
	menu := &fakeSelector{indices: []int{1, 0}, key: picker.CopyKey}
	selected, key, err := picker.Choose(t.Context(), items, menu, true)
	if err != nil || key != picker.CopyKey || !slices.Equal(selected, []string{"b", "a"}) {
		t.Fatalf("Choose = %v, %q, %v", selected, key, err)
	}
}

func TestInvalidSelection(t *testing.T) {
	rows := []string{"only"}
	for _, indices := range [][]int{nil, {-1}, {1}, {0, 0}} {
		got, err := picker.One(t.Context(), picker.Strings(rows), &fakeSelector{indices: indices})
		if got != "" || !errors.Is(err, picker.ErrSelection) {
			t.Errorf("One(%v) = %q, %v", indices, got, err)
		}
	}
	if _, err := picker.Many(t.Context(), picker.Rows(rows, []int{}), nil); !errors.Is(err, picker.ErrSelection) {
		t.Errorf("mismatched rows: %v", err)
	}
	if _, err := picker.One(t.Context(), picker.Strings(nil), picker.Auto("View")); !errors.Is(err, picker.ErrEmpty) {
		t.Errorf("empty rows: %v", err)
	}
	menu := &fakeSelector{indices: []int{0}, key: picker.CopyKey, err: context.Canceled}
	got, key, err := picker.Choose(t.Context(), picker.Strings(rows), menu, true)
	if got != nil || key != "" || !errors.Is(err, context.Canceled) {
		t.Errorf("cancel = %v, %q, %v", got, key, err)
	}
}
