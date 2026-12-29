package main

import (
	"slices"
	"testing"
)

func TestFileURLs(t *testing.T) {
	const (
		path = "docs/one:two\nthree.md"
		line = "Endpoints: http://localhost:8080 and https://example.org/api"
		last = "https://example.org/docs"
	)
	got := fileURLs(path + "\x0042\x00" + line + "\nREADME.md\x001\x00" + last)
	want := []urlEntry{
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
	got := commitURLs("abc1234\x00" + subject + "\n\nSome text\n" + line + "\n\x00def5678\x00" + last + "\x00")
	want := []urlEntry{
		{source: "[git] abc1234", address: "https://example.org/guide", preview: subject},
		{source: "[git] abc1234", address: "https://example.org/api", preview: subject + "\n" + line},
		{source: "[git] def5678", address: last, preview: last},
	}
	if !slices.Equal(got, want) {
		t.Errorf("commitURLs() = %q, want %q", got, want)
	}
}
