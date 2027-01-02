package lines_test

import (
	"slices"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/core/lines"
)

func TestUniqueKeepsFirstNonemptyOccurrence(t *testing.T) {
	input := []string{"", "two", "one", "two", " ", "", "one", "two "}
	want := []string{"two", "one", " ", "two "}
	if got := lines.Unique(input); !slices.Equal(got, want) {
		t.Fatalf("Unique(%q) = %q, want %q", input, got, want)
	}
}
