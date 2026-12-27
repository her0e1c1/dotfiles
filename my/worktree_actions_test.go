package main

import (
	"slices"
	"testing"
)

func TestParseWorktrees(t *testing.T) {
	data := "worktree /main dir\x00HEAD abc\x00branch refs/heads/feat/a\x00\x00" +
		"worktree /other\npath\x00HEAD def\x00detached\x00locked reason\x00\x00" +
		"worktree /gone\x00prunable missing\x00\x00"
	want := []worktree{
		{path: "/main dir", head: "abc", branch: "feat/a"},
		{path: "/other\npath", head: "def", locked: true},
		{path: "/gone", unavailable: true},
	}
	if got := parseWorktrees(data); !slices.Equal(got, want) {
		t.Fatalf("got %#v, want %#v", got, want)
	}
}
