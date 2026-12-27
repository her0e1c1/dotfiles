package main

import (
	"slices"
	"strings"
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

func FuzzParseWorktrees(f *testing.F) {
	f.Add("/main dir", "feat/a", "/other\npath")
	f.Add("/日本語", "refs/heads/topic", "/locked reason")
	f.Fuzz(func(t *testing.T, path, branch, detached string) {
		if path == "" || detached == "" || strings.Contains(path+branch+detached, "\x00") {
			t.Skip()
		}
		data := "worktree " + path + "\x00HEAD abc\x00branch refs/heads/" + branch + "\x00locked\x00\x00" +
			"worktree " + detached + "\x00HEAD def\x00detached\x00\x00"
		want := []worktree{
			{path: path, head: "abc", branch: branch, locked: true},
			{path: detached, head: "def"},
		}
		if got := parseWorktrees(data); !slices.Equal(got, want) {
			t.Fatalf("parseWorktrees(%q) = %#v, want %#v", data, got, want)
		}
	})
}
