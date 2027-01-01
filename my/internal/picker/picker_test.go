package picker_test

import (
	"context"
	"errors"
	"slices"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/picker"
)

type fakePicker struct {
	rows    []string
	multi   bool
	indices []int
	key     string
	err     error
}

func (f *fakePicker) Select(_ context.Context, req picker.Request) (picker.Selection, error) {
	f.rows, f.multi = req.Rows, req.Multi
	return picker.Selection{Indices: f.indices, Key: f.key}, f.err
}

func TestTypedSelection(t *testing.T) {
	type project struct{ name string }
	labels := []string{"display A", "display B"}
	projects := []project{{"a"}, {"b"}}
	items := picker.Rows(labels, projects)
	fake := &fakePicker{indices: []int{1}}
	got, err := picker.One(t.Context(), fake, items, picker.Plain("Test"))
	if err != nil || got != projects[1] || fake.multi || !slices.Equal(fake.rows, labels) {
		t.Fatalf("One = %v, %v, fake = %+v", got, err, fake)
	}
	fake.indices = []int{1, 0}
	many, err := picker.Many(t.Context(), fake, items, picker.Plain("Test"))
	if err != nil || !fake.multi || !slices.Equal(many, []project{projects[1], projects[0]}) {
		t.Fatalf("Many = %v, %v, fake = %+v", many, err, fake)
	}
}

func TestCopySelection(t *testing.T) {
	items := picker.Strings([]string{"a", "b"})
	fake := &fakePicker{indices: []int{1, 0}, key: picker.CopyKey}
	selected, key, err := picker.Choose(t.Context(), fake, items, picker.Plain("Test"), true)
	if err != nil || key != picker.CopyKey || !slices.Equal(selected, []string{"b", "a"}) {
		t.Fatalf("Choose = %v, %q, %v", selected, key, err)
	}
}

func TestInvalidSelection(t *testing.T) {
	rows := []string{"only"}
	for _, indices := range [][]int{nil, {-1}, {1}, {0, 0}} {
		got, err := picker.One(t.Context(), &fakePicker{indices: indices}, picker.Strings(rows), picker.Plain("Test"))
		if got != "" || !errors.Is(err, picker.ErrSelection) {
			t.Errorf("One(%v) = %q, %v", indices, got, err)
		}
	}
	_, err := picker.Many(t.Context(), nil, picker.Rows(rows, []int{}), picker.Plain("Test"))
	if !errors.Is(err, picker.ErrSelection) {
		t.Errorf("mismatched rows: %v", err)
	}
	_, err = picker.One(t.Context(), picker.New(), picker.Strings(nil), picker.Auto("View"))
	if !errors.Is(err, picker.ErrEmpty) {
		t.Errorf("empty rows: %v", err)
	}
	fake := &fakePicker{indices: []int{0}, key: picker.CopyKey, err: context.Canceled}
	got, key, err := picker.Choose(t.Context(), fake, picker.Strings(rows), picker.Plain("Test"), true)
	if got != nil || key != "" || !errors.Is(err, context.Canceled) {
		t.Errorf("cancel = %v, %q, %v", got, key, err)
	}
}
