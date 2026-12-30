package git

import (
	"slices"
	"strings"
	"testing"
)

func TestParseWorktrees(t *testing.T) {
	data := "worktree /main dir\x00HEAD abc\x00branch refs/heads/feat/a\x00\x00" +
		"worktree /other\npath\x00HEAD def\x00detached\x00locked reason\x00\x00" +
		"worktree /gone\x00prunable missing\x00\x00"
	want := []Worktree{
		{Path: "/main dir", Head: "abc", Branch: "feat/a"},
		{Path: "/other\npath", Head: "def", Locked: true},
		{Path: "/gone", Unavailable: true},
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
		want := []Worktree{
			{Path: path, Head: "abc", Branch: branch, Locked: true},
			{Path: detached, Head: "def"},
		}
		if got := parseWorktrees(data); !slices.Equal(got, want) {
			t.Fatalf("parseWorktrees(%q) = %#v, want %#v", data, got, want)
		}
	})
}
