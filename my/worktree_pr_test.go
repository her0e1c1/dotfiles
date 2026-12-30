package main

import (
	"os"
	"strings"
	"testing"
)

func TestParsePRNumber(t *testing.T) {
	for _, number := range []string{"1", "42", "12345"} {
		if got, err := parsePRNumber(number); err != nil || got != number {
			t.Errorf("parsePRNumber(%q) = %q, %v", number, got, err)
		}
	}
	for _, number := range []string{"", "0", "01", "+2", "-1", "1/../2", "1\n", "999999999999999999999"} {
		if _, err := parsePRNumber(number); err == nil {
			t.Errorf("parsePRNumber(%q) succeeded", number)
		}
	}
}

func setupReview(t *testing.T) string {
	t.Helper()
	root := setupWorktree(t)
	gitRun(t, "tag", "review", gitRun(t, "commit-tree", "HEAD^{tree}", "-p", "HEAD", "-m", "review"))
	stub(t, "gh", `echo "$*" >>"$HOME/requests"
case "$1 $2" in
  'pr list') cat "$HOME/prs" ;;
  'pr checkout')
    [[ $4 == --detach && $5 == --worktree && $6 == */.worktrees/pr-"$3" ]] || exit 2
    [[ ! -e $HOME/fail ]] || exit 9
    git worktree add --detach "$6" review ;;
  *) exit 2 ;;
esac`)
	stubPicker(t)
	return root + "pr-"
}

func TestWorktreeReview(t *testing.T) {
	review := setupReview(t) + "42"
	writeFile(t, ".env", "local")
	writeFile(t, "local", "editing")
	gitRun(t, "add", "local")
	head := gitRun(t, "rev-parse", "HEAD")
	checkEqual(t, wt(t, "pr", "42"), review)
	checkEqual(t, gitRun(t, "rev-parse", "HEAD"), head)
	checkEqual(t, gitRun(t, "branch", "--show-current"), "master")
	checkEqual(t, gitRun(t, "show", ":local"), "editing")
	checkEqual(t, gitRun(t, "-C", review, "rev-parse", "HEAD"), gitRun(t, "rev-parse", "review"))
	checkEqual(t, gitRun(t, "-C", review, "branch", "--show-current"), "")
	writeFile(t, review+"/notes", "draft")
	checkEqual(t, wt(t, "pr", "42", "-c"), review)
	checkEqual(t, readFile(t, review+"/notes"), "draft")
	checkAbsent(t, review+"/.env")
	checkEqual(t, readFile(t, os.Getenv("HOME")+"/requests"), "pr checkout 42 --detach --worktree "+review+"\n")
}

func TestWorktreeReviewSettings(t *testing.T) {
	review := setupReview(t) + "12"
	t.Chdir(wt(t, "feature"))
	writeFile(t, ".env", "local")
	writeFile(t, "mise.local.toml", "tools")
	mkdir(t, "src")
	t.Chdir("src")
	checkEqual(t, wt(t, "pr", "12", "-c"), review)
	checkEqual(t, readFile(t, review+"/.env"), "local")
	checkEqual(t, readFile(t, review+"/mise.local.toml"), "tools")
}

func TestWorktreeReviewFilters(t *testing.T) {
	for _, tc := range []struct{ flag, query, empty string }{
		{"", "", ""},
		{"--mine", " --author @me", " authored by you"},
		{"--review-requested", " --search review-requested:@me", " awaiting your review"},
	} {
		t.Run("pr"+tc.flag, func(t *testing.T) {
			review := setupReview(t) + "23"
			home := os.Getenv("HOME")
			args := strings.Fields("wt pr " + tc.flag)
			writeFile(t, home+"/prs", "")
			got := runCLI(t, 1, "", args...)
			checkEqual(t, got.err, "my worktree pr: no open pull requests"+tc.empty+"\n")
			checkAbsent(t, home+"/candidates", ".worktrees")
			const prs = "1\tFirst\n23\tTitle with spaces\n"
			writeFile(t, home+"/prs", prs)
			runCLI(t, 0, "", args...)
			checkAbsent(t, ".worktrees")
			checkEqual(t, readFile(t, home+"/candidates"), prs)
			writeFile(t, home+"/selection", "23\tTitle with spaces\n")
			checkEqual(t, runCLI(t, 0, "", args...).out, review+"\n")
			checkContains(t, readFile(t, home+"/requests"), "pr list --state open"+tc.query+" --limit")
		})
	}
}

func TestWorktreeReviewRejectsInvalidRequests(t *testing.T) {
	root := setupReview(t)
	home := os.Getenv("HOME")
	for _, args := range []string{"-m -r", "--mine 42", "42 --review-requested", "1 2"} {
		runCLI(t, 2, "", append([]string{"wt", "pr"}, strings.Fields(args)...)...)
	}
	wt(t, "pr-42")
	mkdir(t, root+"3")
	linkPath(t, home, root+"4")
	for _, number := range []string{"../42", "42", "3", "4"} {
		runCLI(t, 1, "", "wt", "pr", number)
	}
	checkAbsent(t, home+"/requests")
	checkEqual(t, gitRun(t, "-C", root+"42", "branch", "--show-current"), "pr-42")
	writeFile(t, home+"/fail", "")
	runCLI(t, 9, "", "wt", "pr", "23", "-c")
	checkAbsent(t, root+"23")
}
