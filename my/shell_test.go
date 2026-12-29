package main

import "testing"

func TestAppendShellWords(t *testing.T) {
	for _, test := range []struct {
		prefix string
		words  []string
		want   string
	}{
		{"cp ./", []string{"my file", "next"}, "cp ./my\\ file next "},
		{"cat ", []string{"a'b", "one\ntwo"}, "cat 'a'\\''b' 'one\ntwo' "},
		{"開く ", []string{"日本語", "$(echo hi)"}, "開く '日本語' '$(echo hi)' "},
		{"curl ", []string{"https://example.org/?a=1&b=2"}, "curl 'https://example.org/?a=1&b=2' "},
	} {
		if got := appendShellWords(test.prefix, test.words); got != test.want {
			t.Errorf("appendShellWords(%q, %q) = %q, want %q", test.prefix, test.words, got, test.want)
		}
	}
}
