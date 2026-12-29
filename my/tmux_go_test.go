package main

import (
	"slices"
	"testing"
)

func TestOtherTmuxSessions(t *testing.T) {
	sessions := []tmuxSession{
		{id: "$1", activity: 100},
		{id: "$2", activity: 20, path: "/repo", cwd: "/other"},
		{id: "$3", activity: 50, cwd: "/repo/src", attached: true},
		{id: "$4", activity: 50, path: "/other", cwd: "/repo"},
	}
	for _, test := range []struct {
		name      string
		checkouts map[string]gitCheckout
		want      []string
	}{
		{"latest first with stable ties", nil, []string{"$3", "$4", "$2"}},
		{"worktree or active pane belongs to repo", map[string]gitCheckout{
			"/repo": {root: "/repo"}, "/repo/src": {root: "/repo"},
		}, []string{"$3", "$2"}},
		{"no sessions in repo", map[string]gitCheckout{}, nil},
		{"include non-Git paths", map[string]gitCheckout{"/other": {}}, []string{"$4"}},
	} {
		t.Run(test.name, func(t *testing.T) {
			got := otherTmuxSessions(slices.Clone(sessions), "$1", test.checkouts)
			var ids []string
			for i := range got {
				ids = append(ids, got[i].id)
			}
			if !slices.Equal(ids, test.want) {
				t.Errorf("otherTmuxSessions() = %q, want %q", ids, test.want)
			}
		})
	}
}

func TestTmuxScopeMatches(t *testing.T) {
	for _, tc := range []struct {
		scope                   tmuxScope
		here, elsewhere, nonGit bool
	}{
		{tmuxScope{}, true, true, true},
		{tmuxScope{here: true}, true, false, false},
		{tmuxScope{elsewhere: true}, false, true, false},
	} {
		for repo, want := range map[string]bool{"/app/.git": tc.here, "/lib/.git": tc.elsewhere, "": tc.nonGit} {
			if got := tc.scope.matches("/app/.git", repo); got != want {
				t.Errorf("%+v.matches(%q) = %t, want %t", tc.scope, repo, got, want)
			}
		}
	}
}

func TestTmuxKeepsTargetsWithoutAWorkingDirectory(t *testing.T) {
	checkouts, err := (tmuxScope{}).checkouts(t.Context(), []string{""}, false)
	if err != nil {
		t.Fatal(err)
	}
	if tree, ok := checkouts[""]; !ok || tree != (gitCheckout{}) {
		t.Errorf("expected an unclassified target, got %v", checkouts)
	}
}
