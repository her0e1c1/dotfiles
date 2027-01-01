package cli_test

import (
	"errors"
	"slices"
	"strings"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/picker"
)

func TestPickerStringsAndIndices(t *testing.T) {
	home := setupCLI(t)
	stubPicker(t)
	var pick picker.Picker = picker.New()
	rows := []string{"alpha", "beta", "gamma"}
	menu := picker.Plain("Test")
	writeFile(t, home+"/selection", "gamma\n")
	one, err := pick.One(t.Context(), rows, menu)
	if err != nil || one != "gamma" {
		t.Fatalf("One = %q, %v", one, err)
	}
	index, err := pick.Index(t.Context(), rows, menu)
	if err != nil || index != 2 {
		t.Fatalf("Index = %d, %v", index, err)
	}
	writeFile(t, home+"/selection", "gamma\nalpha\n")
	many, err := pick.Many(t.Context(), rows, menu)
	if err != nil || !slices.Equal(many, []string{"gamma", "alpha"}) {
		t.Fatalf("Many = %q, %v", many, err)
	}
	indices, err := pick.Indices(t.Context(), rows, menu)
	if err != nil || !slices.Equal(indices, []int{2, 0}) {
		t.Fatalf("Indices = %v, %v", indices, err)
	}
}

func TestPickerChoose(t *testing.T) {
	home := setupCLI(t)
	stubPicker(t)
	pick := picker.New()
	rows := []string{"first", "last"}
	menu := picker.Records("Test")
	menu.Keys = []string{picker.CopyKey}
	menu.Multi = true
	writeFile(t, home+"/selection", "ctrl-y\x00last\x00first\x00")
	result, err := pick.Choose(t.Context(), rows, menu)
	if err != nil || result.Key != picker.CopyKey || !slices.Equal(result.Indices, []int{1, 0}) {
		t.Fatalf("Choose = %+v, %v", result, err)
	}
	checkContains(t, readFile(t, home+"/args"), "--multi", "--expect", "ctrl-y")
}

func TestPickerRejectsInvalidSelection(t *testing.T) {
	home := setupCLI(t)
	stubPicker(t)
	pick := picker.New()
	menu := picker.Auto("View")
	if _, err := pick.One(t.Context(), nil, menu); !errors.Is(err, picker.ErrEmpty) {
		t.Fatal(err)
	}
	checkAbsent(t, home+"/args")
	for _, reply := range []string{"unknown\n", "first\nlast\n"} {
		writeFile(t, home+"/selection", reply)
		if _, err := pick.Index(t.Context(), []string{"first", "last"}, menu); !errors.Is(err, picker.ErrSelection) {
			t.Errorf("Index(%q) returned %v", reply, err)
		}
	}
}

func TestPickerStream(t *testing.T) {
	home := setupCLI(t)
	stubPicker(t)
	writeFile(t, home+"/selection", "beta\n")
	row, err := picker.New().Stream(t.Context(), strings.NewReader("alpha\nbeta\n"), picker.Plain("Test"))
	if err != nil || row != "beta" {
		t.Fatalf("Stream = %q, %v", row, err)
	}
	checkEqual(t, readFile(t, home+"/candidates"), "alpha\nbeta\n")
	checkContains(t, readFile(t, home+"/args"), "Test > ", "--no-multi")
}
