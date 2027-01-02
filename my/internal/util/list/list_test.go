package list_test

import (
	"strings"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/util/list"
)

type table [][]string

func (t table) Header() []string { return t[0] }
func (t table) Rows() [][]string { return t[1:] }

func TestWrite(t *testing.T) {
	for _, tc := range []struct {
		name  string
		table table
		want  string
	}{
		{"no rows", table{{"A"}}, ""},
		{"wide and control characters", table{
			{"CI", "NAME", "LAST"},
			{"✅", "日本語", "x"},
			{"", "a\tb…", ""},
		}, "CI  NAME    LAST\n✅  日本語  x\n    a\\tb…\n"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			var out strings.Builder
			if err := list.Write(&out, tc.table); err != nil || out.String() != tc.want {
				t.Errorf("Write = %q, %v, want %q", out.String(), err, tc.want)
			}
		})
	}
}
