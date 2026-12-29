package main

import "testing"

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
		{"curl ", []string{"https://example.org/?a=1&b=2"}, shellQuote, "curl 'https://example.org/?a=1&b=2' "},
	} {
		if got := appendShellWords(test.prefix, test.words, test.quote); got != test.want {
			t.Errorf("appendShellWords(%q, %q) = %q, want %q", test.prefix, test.words, got, test.want)
		}
	}
}
