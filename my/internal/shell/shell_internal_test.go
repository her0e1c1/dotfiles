package shell

import (
	"io"
	"testing"
)

func TestAppendShellWords(t *testing.T) {
	for _, test := range []struct {
		prefix string
		words  []string
		quote  func(string) string
		want   string
	}{
		{"cp ./", []string{"my file", "next"}, escapePath, "cp ./my\\ file next "},
		{"cat ", []string{"a'b", "one\ntwo"}, escapePath, "cat a\\'b 'one\ntwo' "},
		{"開く ", []string{"日本語", "$(echo hi)"}, escapePath, "開く 日本語 \\$\\(echo\\ hi\\) "},
		{"curl ", []string{"https://example.org/?a=1&b=2"}, Quote, "curl 'https://example.org/?a=1&b=2' "},
	} {
		if got := AppendWords(test.prefix, test.words, test.quote); got != test.want {
			t.Errorf("appendShellWords(%q, %q) = %q, want %q", test.prefix, test.words, got, test.want)
		}
	}
}

func TestReadlineRejectsNUL(t *testing.T) {
	sh := Session{Script: io.Discard}
	if err := sh.SetReadline("before", "after\x00"); err == nil || err.Error() != "Bash script contains a NUL byte" {
		t.Fatalf("SetReadline returned %v", err)
	}
}
