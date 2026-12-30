package tmux

import (
	"slices"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/worktree"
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
	branches := parseBranches(refs)
	trees := []git.Worktree{{Path: "/project", Branch: "main"}}
	choices := branchChoices(branches, trees, nil)
	if got := branchRows(choices); !slices.Equal(got, want) {
		t.Fatalf("got %q, want %q", got, want)
	}
	occupied := map[string]bool{"/project": true}
	choices = branchChoices(branches, trees, occupied)
	if got := branchRows(choices); !slices.Equal(got, []string{want[0], want[2]}) {
		t.Errorf("expected only remote branches for feat/login, got %q", got)
	}
}

func TestResolveTmuxBranch(t *testing.T) {
	branches := []worktree.Branch{
		{Name: "main", Remote: "origin"},
		{Name: "main", Remote: ""},
		{Name: "feat/login", Remote: "team"},
		{Name: "feat/login", Remote: "origin"},
		{Name: "topic", Remote: "team"},
		{Name: "topic", Remote: "fork"},
		{Name: "team/topic", Remote: ""},
		{Name: "only", Remote: "team"},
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
		got, err := resolveBranch(branches, tc.input)
		if err != nil || got.Name != tc.name || got.Remote != tc.remote {
			t.Errorf("resolveTmuxBranch(%q) = %+v, %v, want %q on %q", tc.input, got, err, tc.name, tc.remote)
		}
	}
	if _, err := resolveBranch(branches, "topic"); err == nil {
		t.Error("expected an ambiguous branch error")
	}
}
