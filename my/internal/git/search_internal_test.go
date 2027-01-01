package git

import (
	"slices"
	"testing"
)

func TestParseGrep(t *testing.T) {
	const path = "docs/one:two\nthree.md"
	got := parseGrep(path + "\x0042\x00Endpoints: http://localhost:8080\nREADME.md\x001\x00https://example.org/docs")
	want := []GrepMatch{
		{Path: path, Number: "42", Text: "Endpoints: http://localhost:8080"},
		{Path: "README.md", Number: "1", Text: "https://example.org/docs"},
	}
	if !slices.Equal(got, want) {
		t.Errorf("parseGrep() = %q, want %q", got, want)
	}
}

func TestParseCommitMessages(t *testing.T) {
	got := parseCommitMessages("abc1234\x00Subject\n\nBody\n\x00def5678\x00https://example.org/original\x00")
	want := []CommitMessage{
		{Hash: "abc1234", Message: "Subject\n\nBody\n"},
		{Hash: "def5678", Message: "https://example.org/original"},
	}
	if !slices.Equal(got, want) {
		t.Errorf("parseCommitMessages() = %q, want %q", got, want)
	}
}
