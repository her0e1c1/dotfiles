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
		indices, action, err := parseSelection(rows, []string{test.key, test.row}, []Key{Bind(CopyKey, "copy")}, false)
		if err != nil || !slices.Equal(indices, []int{test.index}) || (action == CopyKey) != test.copyRequested {
			t.Errorf("parseSelection(%q, %q) = %v, %v, %v", test.key, test.row, indices, action, err)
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
		if _, _, err := parseSelection(rows, result, []Key{Bind(CopyKey, "copy")}, false); !errors.Is(err, ErrSelection) {
			t.Errorf("parseSelection(%q) returned %v, want errSelection", result, err)
		}
	}
}

func TestKeyedMultiSelection(t *testing.T) {
	rows := []string{"first", "second"}
	for _, key := range []string{"", "ctrl-y"} {
		indices, action, err := parseSelection(rows, []string{key, rows[1], rows[0]}, []Key{Bind(CopyKey, "copy")}, true)
		if err != nil || !slices.Equal(indices, []int{1, 0}) || action != KeyName(key) {
			t.Errorf("parseSelection(%q) = %v, %v, %v", key, indices, action, err)
		}
	}
	for _, result := range [][]string{{"ctrl-y"}, {"ctrl-y", rows[0], "unknown"}, {"ctrl-x", rows[0]}} {
		indices, action, err := parseSelection(rows, result, []Key{Bind(CopyKey, "copy")}, true)
		if indices != nil || action != "" || !errors.Is(err, ErrSelection) {
			t.Errorf("parseSelection(%q) = %v, %v, %v", result, indices, action, err)
		}
	}
}

func TestHeader(t *testing.T) {
	m := History("Pick", "go", nil)
	m.Preview = Logs("true")
	m.Keys = []Key{Bind("ctrl-k", "stop"), Bind("tab", "insert")}
	m.Copy, m.Caption = "path", "NAME  PATH"
	const keys = "Enter: go   Ctrl-V: logs   Ctrl-K: stop   Tab: insert   Ctrl-Y: copy path\nNAME  PATH"
	if got := m.header(true, 0); got != "Tab: select multiple   "+keys {
		t.Errorf("header(true, 0) = %q", got)
	}
	if got := m.header(false, 0); got != keys {
		t.Errorf("header(false, 0) = %q", got)
	}
	const wrapped = "Enter: go   Ctrl-V: logs\nCtrl-K: stop   Tab: insert\nCtrl-Y: copy path\nNAME  PATH"
	if got := m.header(false, len("Ctrl-K: stop   Tab: insert")); got != wrapped {
		t.Errorf("header(false, 26) = %q", got)
	}
	if got := Plain("Pick", "open").header(false, 0); got != "Enter: open" {
		t.Errorf("plain header = %q", got)
	}
}
