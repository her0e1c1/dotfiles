package main

import (
	"strings"
	"testing"
	"unicode/utf8"
)

func TestMatchHistory(t *testing.T) {
	const command = "Git Straße"
	if line, ok := matchHistory(command, nil, "1;33"); !ok || line != command {
		t.Errorf("unfiltered history = %q, %v", line, ok)
	}
	if line, ok := matchHistory(command, []string{"git", "strasse"}, ""); !ok || line != command {
		t.Errorf("uncolored match = %q, %v", line, ok)
	}
	if _, ok := matchHistory(command, []string{"git", "log"}, "1;33"); ok {
		t.Error("matched only one of two required terms")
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

func FuzzHighlight(f *testing.F) {
	const on, off = "\033[1;33m", "\033[0m"
	const maxTermBytes = 256
	strip := strings.NewReplacer(on, "", off, "")
	f.Add("Straße!", "SS")
	f.Add("banana", "ana")
	f.Add("\xff日本語", "本")
	f.Add("git log", "show")
	f.Fuzz(func(t *testing.T, text, word string) {
		if word == "" || len(word) > maxTermBytes || !utf8.ValidString(word) || strings.Contains(text, "\033") {
			t.Skip()
		}
		folded, term := fold.String(text), fold.String(word)
		got := highlight(text, folded, []string{term}, "1;33")
		matched := strings.Contains(folded, term)
		if strings.Contains(got, on) != matched || strings.Count(got, on) != strings.Count(got, off) {
			t.Fatalf("unexpected highlighting of %q in %q: %q", word, text, got)
		}
		if plain := strip.Replace(got); plain != text {
			t.Fatalf("stripped highlight = %q, want %q", plain, text)
		}
	})
}
