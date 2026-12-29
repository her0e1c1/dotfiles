package main

import (
	"slices"
	"testing"
)

func TestTmuxBranchRows(t *testing.T) {
	refs := "refs/remotes/origin/main\t\nrefs/remotes/origin/HEAD\trefs/remotes/origin/main\n" +
		"refs/remotes/team/feat/login\t\nrefs/heads/main\t\nrefs/remotes/origin/feat/login\t\n" +
		"refs/remotes/archive/HEAD\t\nrefs/remotes/team/current\trefs/remotes/team/feat/login"
	want := []string{
		"refs/remotes/team/feat/login\t[team]\tfeat/login",
		"refs/heads/main\t[local]\tmain",
		"refs/remotes/origin/feat/login\t[origin]\tfeat/login",
	}
	branches := parseTmuxBranches(refs)
	trees := []worktree{{path: "/project", branch: "main"}}
	choices := tmuxBranchChoices(branches, trees, nil)
	if got := tmuxBranchRows(choices); !slices.Equal(got, want) {
		t.Fatalf("got %q, want %q", got, want)
	}
	occupied := map[string]bool{"/project": true}
	choices = tmuxBranchChoices(branches, trees, occupied)
	if got := tmuxBranchRows(choices); !slices.Equal(got, []string{want[0], want[2]}) {
		t.Errorf("expected only remote branches for feat/login, got %q", got)
	}
}

func TestResolveTmuxBranch(t *testing.T) {
	branches := []tmuxBranch{
		{"main", "origin"},
		{"main", ""},
		{"feat/login", "team"},
		{"feat/login", "origin"},
		{"topic", "team"},
		{"topic", "fork"},
		{"team/topic", ""},
		{"only", "team"},
	}
	for _, tc := range []struct {
		input, name, remote string
	}{
		{"main", "main", ""},
		{"feat/login", "feat/login", "origin"},
		{"team/feat/login", "feat/login", "team"},
		{"team/topic", "team/topic", ""},
		{"fork/topic", "topic", "fork"},
		{"only", "only", "team"},
		{"feat/new", "feat/new", ""},
	} {
		got, err := resolveTmuxBranch(branches, tc.input)
		if err != nil || got.name != tc.name || got.remote != tc.remote {
			t.Errorf("resolveTmuxBranch(%q) = %+v, %v, want %q on %q", tc.input, got, err, tc.name, tc.remote)
		}
	}
	if _, err := resolveTmuxBranch(branches, "topic"); err == nil {
		t.Error("expected an ambiguous branch error")
	}
}
