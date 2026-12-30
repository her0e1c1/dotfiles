package main

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
)

func TestTraefikHost(t *testing.T) {
	for _, tc := range []struct {
		service, branch, repo, override, want string
	}{
		{"", "", "Shop", "", "shop.localhost"},
		{"", "feat/Login", "Shop", "", "feat-login.shop.localhost"},
		{"API", "", "My.Shop", "", "api.my-shop.localhost"},
		{"--API_v2", "feat///新規-Login!", "Shop", "", "api-v2.feat-login.shop.localhost"},
		{"API", "feat/login", "Shop", "demo", "demo.localhost"},
		{"API", "feat/login", "Shop", "Web.My_Demo", "web.my-demo.localhost"},
		{"", "", "日本語", "API.demo.LOCALHOST", "api.demo.localhost"},
		{"", "", strings.Repeat("x", 63), "", strings.Repeat("x", 63) + ".localhost"},
	} {
		got, err := traefikHost(tc.service, tc.branch, tc.repo, tc.override)
		if err != nil || got != tc.want {
			t.Errorf("traefikHost(%+v) = %q, %v", tc, got, err)
		}
	}
}

func TestTraefikHostRejectsInvalidLabels(t *testing.T) {
	for _, tc := range []struct{ service, branch, repo, override string }{
		{"", "", "", ""},
		{"!!!", "", "shop", ""},
		{"", "日本語", "shop", ""},
		{"", "", strings.Repeat("x", 64), ""},
		{"", "", "shop", "api..demo"},
		{"", "", "shop", ".localhost"},
		{"", "", "shop", strings.Repeat(strings.Repeat("x", 63)+".", 4) + "demo"},
	} {
		got, err := traefikHost(tc.service, tc.branch, tc.repo, tc.override)
		if err == nil || !strings.Contains(err.Error(), "--host") {
			t.Errorf("traefikHost(%+v) = %q, %v, want --host hint", tc, got, err)
		}
	}
}

func traefikTestDir(t *testing.T) string {
	t.Helper()
	parent, err := filepath.EvalSymlinks(t.TempDir())
	if err != nil {
		t.Fatal(err)
	}
	t.Setenv("GIT_CEILING_DIRECTORIES", parent)
	t.Setenv("GIT_CONFIG_GLOBAL", os.DevNull)
	for _, key := range []string{"GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE"} {
		t.Setenv(key, "")
		if err := os.Unsetenv(key); err != nil {
			t.Fatal(err)
		}
	}
	return parent
}

func TestTraefikProject(t *testing.T) {
	parent := traefikTestDir(t)
	t.Chdir(parent)
	main := filepath.Join(parent, "shop")
	if err := os.Mkdir(main, 0o700); err != nil {
		t.Fatal(err)
	}
	git := func(args ...string) {
		t.Helper()
		if _, err := output(t.Context(), "git", append([]string{"-C", main}, args...)...); err != nil {
			t.Fatalf("git %v: %v", args, err)
		}
	}
	check := func(dir, wantRoot, wantBranch string) {
		t.Helper()
		root, repo, branch, err := traefikProject(t.Context(), dir)
		if err != nil || root != wantRoot || repo != "shop" || branch != wantBranch {
			t.Errorf("traefikProject(%q) = %q, %q, %q, %v, want %q, shop, %q",
				dir, root, repo, branch, err, wantRoot, wantBranch)
		}
	}
	check("shop", main, "")
	git("init", "-q", "-b", "main")
	git("-c", "user.name=Test", "-c", "user.email=test@example.org", "commit", "-qm", "init", "--allow-empty")
	check(main, main, "")
	git("branch", "-m", "master")
	check(main, main, "")
	git("symbolic-ref", "refs/remotes/origin/HEAD", "refs/remotes/origin/trunk")
	check(main, main, "master")
	git("branch", "-m", "trunk")
	check(main, main, "")
	feature := filepath.Join(parent, "login")
	git("worktree", "add", "-q", "-b", "feat/login", feature)
	src := filepath.Join(feature, "src")
	if err := os.Mkdir(src, 0o700); err != nil {
		t.Fatal(err)
	}
	check(src, feature, "feat/login")
	pr := filepath.Join(main, ".worktrees", "pr-123")
	git("worktree", "add", "-q", "--detach", pr)
	check(pr, pr, "pr-123")
	codex := filepath.Join(parent, ".codex", "worktrees", "fb42", "shop")
	git("worktree", "add", "-q", "--detach", codex)
	check(codex, codex, "fb42")
}
