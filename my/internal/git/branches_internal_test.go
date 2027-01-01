package git

import (
	"slices"
	"testing"
)

func TestParseBranches(t *testing.T) {
	refs := "refs/remotes/origin/main\t\nrefs/remotes/origin/HEAD\trefs/remotes/origin/main\n" +
		"refs/remotes/team/feat/login\t\nrefs/heads/main\t\nrefs/remotes/origin/feat/login\t\n" +
		"refs/remotes/archive/HEAD\t\nrefs/remotes/team/current\trefs/remotes/team/feat/login"
	want := []Branch{
		{Name: "main", Remote: "origin"},
		{Name: "feat/login", Remote: "team"},
		{Name: "main", Remote: ""},
		{Name: "feat/login", Remote: "origin"},
	}
	if got := parseBranches(refs); !slices.Equal(got, want) {
		t.Errorf("parseBranches() = %v, want %v", got, want)
	}
}
