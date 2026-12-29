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
		name     string
		projects map[string]goProject
		want     []string
	}{
		{"latest first with stable ties", nil, []string{"$3", "$4", "$2"}},
		{"worktree or active pane belongs to repo", map[string]goProject{
			"/repo": {main: "/repo"}, "/repo/src": {main: "/repo"},
		}, []string{"$3", "$2"}},
		{"no sessions in repo", map[string]goProject{}, nil},
	} {
		t.Run(test.name, func(t *testing.T) {
			got := otherTmuxSessions(slices.Clone(sessions), "$1", test.projects)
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
