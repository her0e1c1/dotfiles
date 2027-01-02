package pathcmd

import (
	"testing"
)

func TestPathQuery(t *testing.T) {
	for _, test := range []struct {
		line, prefix, query string
	}{
		{"", "", ""},
		{"--name", "", "--name"},
		{"cp ", "cp ", ""},
		{`cp --from=./my\ fi`, "cp --from=./", "my fi"},
		{`cat a\=b\|c`, "cat ", "a=b|c"},
		{`ls foo\\ next`, `ls foo\\ `, "next"},
		{`ls 報告書\`, "ls ", "報告書"},
		{"cat<file", "cat<", "file"},
		{"ls　日本語", "ls　", "日本語"},
	} {
		prefix, query := pathQuery(test.line)
		if prefix != test.prefix || query != test.query {
			t.Errorf("pathQuery(%q) = %q, %q, want %q, %q", test.line, prefix, query, test.prefix, test.query)
		}
	}
}
