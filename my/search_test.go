package main

import (
	"slices"
	"testing"
)

func TestListTerms(t *testing.T) {
	tests := []struct {
		kind         string
		words, terms []string
		deleting     bool
	}{
		{"ch", nil, nil, false},
		{"ch", []string{"git", "log"}, []string{"git", "log"}, false},
		{"ch", []string{"git", "--delete"}, []string{"git"}, true},
		{"ch", []string{"--delete", "git"}, []string{"--delete", "git"}, false},
		{"ch", []string{"--", "git", "--delete"}, []string{"git", "--delete"}, false},
		{"rh", []string{"--", "--delete"}, []string{"--delete"}, false},
	}
	for _, test := range tests {
		terms, deleting, err := listTerms(test.kind, test.words)
		if err != nil || !slices.Equal(terms, test.terms) || deleting != test.deleting {
			t.Errorf("listTerms(%q, %q) = %q, %v, %v", test.kind, test.words, terms, deleting, err)
		}
	}
	for kind, words := range map[string][]string{
		"ch": {"--delete"},
		"dh": {" ", "--delete"},
		"bh": {"main", "--delete"},
		"rh": {"work", "--delete"},
	} {
		_, _, err := listTerms(kind, words)
		if _, ok := err.(usage); !ok {
			t.Errorf("listTerms(%q, %q) = %v, want a usage error", kind, words, err)
		}
	}
}

func TestHighlight(t *testing.T) {
	const on, off = "\033[1;33m", "\033[0m"
	tests := []struct {
		text  string
		terms []string
		want  string
	}{
		{"git log", []string{"show"}, "git log"},
		{"Git Log git", []string{"git"}, on + "Git" + off + " Log " + on + "git" + off},
		{"banana", []string{"ana"}, "b" + on + "anana" + off},
		{"git log", []string{"git ", "log"}, on + "git log" + off},
		{"Straße!", []string{"strasse"}, on + "Straße" + off + "!"},
		{"\xff日本語", []string{"本"}, "\xff日" + on + "本" + off + "語"},
	}
	for _, test := range tests {
		if got := highlight(test.text, fold.String(test.text), test.terms, "1;33"); got != test.want {
			t.Errorf("highlight(%q, %q) = %q, want %q", test.text, test.terms, got, test.want)
		}
	}
}
