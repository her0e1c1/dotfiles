package tmux

import (
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
)

func TestSessionName(t *testing.T) {
	taken := map[string]bool{"shop": true, "shop-2": true}
	for _, tc := range []struct {
		repo, branch, path, want string
	}{
		{"/src/news", "feat/login", "/src/news", "news"},
		{"/src/shop", "feat/login", "/reviews/login", "shop@feat/login"},
		{"/src/shop", "main", "/src/shop", "shop-3"},
		{"/src/shop", "", "/reviews/pr-7", "shop@pr-7"},
		{"/src/shop", "", "/reviews/9c44/shop", "shop@9c44"},
		{"/src/abc.def 日本語", "#12", "/src/app", "abc-def-日本語@12"},
		{"/src/:", "", "/src/:", "worktree"},
	} {
		project := git.Project{Main: tc.repo, Branch: tc.branch}
		if got := sessionName(project, tc.path, taken); got != tc.want {
			t.Errorf("sessionName(%+v, %q) = %q, want %q", project, tc.path, got, tc.want)
		}
	}
}
