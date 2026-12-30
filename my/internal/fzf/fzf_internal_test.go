package fzf

import (
	"errors"
	"slices"
	"testing"
)

func TestSelectionIndices(t *testing.T) {
	rows := []string{"same", "id\tlabel\nnext", "same", "last"}
	for _, test := range []struct {
		selected []string
		want     []int
	}{
		{[]string{"same"}, []int{0}},
		{[]string{"last", "same", rows[1], "last"}, []int{3, 0, 1, 3}},
	} {
		got, err := selectionIndices(rows, test.selected)
		if err != nil || !slices.Equal(got, test.want) {
			t.Errorf("selectionIndices(%q) = %v, %v, want %v", test.selected, got, err, test.want)
		}
	}
	for _, selected := range [][]string{{}, {"id\tlabel"}, {"same", "id\tforged\nnext"}} {
		if got, err := selectionIndices(rows, selected); got != nil || !errors.Is(err, ErrSelection) {
			t.Errorf("selectionIndices(%q) = %v, %v, want nil, errSelection", selected, got, err)
		}
	}
}

func TestKeyedSelection(t *testing.T) {
	rows := []string{"[branch]\tfix", "[file]\t/tmp/a\tproject"}
	for _, test := range []struct {
		key, row      string
		index         int
		copyRequested bool
	}{
		{"", rows[0], 0, false},
		{"", rows[1], 1, false},
		{"ctrl-y", rows[0], 0, true},
		{"ctrl-y", rows[1], 1, true},
	} {
		indices, copyRequested, err := keyedSelection(rows, []string{test.key, test.row}, false)
		if err != nil || !slices.Equal(indices, []int{test.index}) || copyRequested != test.copyRequested {
			t.Errorf("keyedSelection(%q, %q) = %v, %v, %v", test.key, test.row, indices, copyRequested, err)
		}
	}
	for _, result := range [][]string{
		{},
		{rows[0]},
		{"", rows[0], rows[1]},
		{"ctrl-x", rows[1]},
		{"ctrl-y", "[branch]\tother"},
		{"", "[file]\t/tmp/a"},
	} {
		if _, _, err := keyedSelection(rows, result, false); !errors.Is(err, ErrSelection) {
			t.Errorf("keyedSelection(%q) returned %v, want errSelection", result, err)
		}
	}
}

func TestKeyedMultiSelection(t *testing.T) {
	rows := []string{"first", "second"}
	for _, key := range []string{"", "ctrl-y"} {
		indices, copyRequested, err := keyedSelection(rows, []string{key, rows[1], rows[0]}, true)
		if err != nil || !slices.Equal(indices, []int{1, 0}) || copyRequested != (key == "ctrl-y") {
			t.Errorf("keyedSelection(%q) = %v, %v, %v", key, indices, copyRequested, err)
		}
	}
	for _, result := range [][]string{{"ctrl-y"}, {"ctrl-y", rows[0], "unknown"}, {"ctrl-x", rows[0]}} {
		indices, copyRequested, err := keyedSelection(rows, result, true)
		if indices != nil || copyRequested || !errors.Is(err, ErrSelection) {
			t.Errorf("keyedSelection(%q) = %v, %v, %v", result, indices, copyRequested, err)
		}
	}
}
