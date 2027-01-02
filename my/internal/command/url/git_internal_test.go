package urlcmd

import (
	"slices"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
)

func TestFileURLs(t *testing.T) {
	const (
		path = "docs/one:two\nthree.md"
		line = "Endpoints: http://localhost:8080 and https://example.org/api"
		last = "https://example.org/docs"
	)
	got := fileURLs([]git.GrepMatch{{Path: path, Number: "42", Text: line}, {Path: "README.md", Number: "1", Text: last}})
	want := []entry{
		{source: "[repo] " + path + ":42", address: "http://localhost:8080", preview: line},
		{source: "[repo] " + path + ":42", address: "https://example.org/api", preview: line},
		{source: "[repo] README.md:1", address: last, preview: last},
	}
	if !slices.Equal(got, want) {
		t.Errorf("fileURLs() = %q, want %q", got, want)
	}
}

func TestCommitURLs(t *testing.T) {
	const (
		subject = "Move docs to https://example.org/guide"
		line    = "See also https://example.org/api"
		last    = "https://example.org/original"
	)
	got := commitURLs([]git.CommitMessage{
		{Hash: "abc1234", Message: subject + "\n\nSome text\n" + line + "\n"}, {Hash: "def5678", Message: last},
	})
	want := []entry{
		{source: "[git] abc1234", address: "https://example.org/guide", preview: subject},
		{source: "[git] abc1234", address: "https://example.org/api", preview: subject + "\n" + line},
		{source: "[git] def5678", address: last, preview: last},
	}
	if !slices.Equal(got, want) {
		t.Errorf("commitURLs() = %q, want %q", got, want)
	}
}
