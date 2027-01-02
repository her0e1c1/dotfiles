package cli_test

import (
	"os"
	"strings"
	"testing"
)

const prFields = "number,title,author,isDraft,state,url,statusCheckRollup"

func setupReview(t *testing.T) string {
	t.Helper()
	root := setupWorktree(t)
	stubReviews(t)
	stubNavigation(t)
	return root + "pr-"
}

func stubReviews(t *testing.T) {
	t.Helper()
	gitRun(t, "tag", "review", gitRun(t, "commit-tree", "HEAD^{tree}", "-p", "HEAD", "-m", "review"))
	t.Setenv("GH_REPO", "owner/reviews")
	stub(t, "gh", `echo "$*" >>"$HOME/requests"
case "$1 $2" in
  'pr list') [[ $GH_REPO == owner/reviews ]] || exit 3; cat "$HOME/prs" ;;
  'pr checkout')
    [[ $4 == --detach && $5 == --worktree && $6 == */.worktrees/pr-"$3" ]] || exit 2
    [[ ! -e $HOME/fail ]] || exit 9
    git worktree add --detach "$6" review ;;
  'pr view')
    [[ $3 != --web || ! -e $HOME/view-error ]] || { cat "$HOME/view-error" >&2; exit 1; } ;;
  *) exit 2 ;;
esac`)
}

func myPR(t *testing.T, args ...string) string {
	t.Helper()
	return strings.TrimSuffix(runCLI(t, 0, "", append([]string{"pr"}, args...)...).out, "\n")
}

func TestPullRequestReview(t *testing.T) {
	review := setupReview(t) + "42"
	writeFile(t, ".env", "local")
	writeFile(t, "local", "editing")
	gitRun(t, "add", "local")
	head := gitRun(t, "rev-parse", "HEAD")
	checkEqual(t, myPR(t, "42"), review)
	checkEqual(t, gitRun(t, "rev-parse", "HEAD"), head)
	checkEqual(t, gitRun(t, "branch", "--show-current"), "master")
	checkEqual(t, gitRun(t, "show", ":local"), "editing")
	checkEqual(t, gitRun(t, "-C", review, "rev-parse", "HEAD"), gitRun(t, "rev-parse", "review"))
	checkEqual(t, gitRun(t, "-C", review, "branch", "--show-current"), "")
	writeFile(t, review+"/notes", "draft")
	checkEqual(t, myPR(t, "42", "-c"), review)
	checkEqual(t, readFile(t, review+"/notes"), "draft")
	checkAbsent(t, review+"/.env")
	checkEqual(t, readFile(t, os.Getenv("HOME")+"/requests"), "pr checkout 42 --detach --worktree "+review+"\n")
	runCLI(t, 2, "", "worktree", "pr", "42")
}

func TestPullRequestReviewSettings(t *testing.T) {
	review := setupReview(t) + "12"
	t.Chdir(wt(t, "feature"))
	writeFile(t, ".env", "local")
	writeFile(t, "mise.local.toml", "tools")
	mkdir(t, "src")
	t.Chdir("src")
	checkEqual(t, myPR(t, "12", "-c"), review)
	checkEqual(t, readFile(t, review+"/.env"), "local")
	checkEqual(t, readFile(t, review+"/mise.local.toml"), "tools")
}

const listedPRs = `[
{"number":1,"title":"Passing","author":{"login":"alice"},"state":"OPEN","url":"https://example.org/1",
 "statusCheckRollup":[{"workflowName":"CI","name":"check","status":"COMPLETED","conclusion":"SUCCESS"}]},
{"number":2,"title":"Rerun passed","author":{"login":"bob"},"isDraft":true,"state":"OPEN",
 "statusCheckRollup":[
  {"workflowName":"CI","name":"check","status":"COMPLETED","conclusion":"SUCCESS","startedAt":"2027-01-02T10:00:00Z"},
  {"workflowName":"CI","name":"check","status":"COMPLETED","conclusion":"FAILURE","startedAt":"2027-01-02T09:00:00Z"},
  {"workflowName":"Lint","name":"check","status":"COMPLETED","conclusion":"SKIPPED"}]},
{"number":3,"title":"Rerun failed","author":{"login":"alice"},"state":"OPEN",
 "statusCheckRollup":[
  {"workflowName":"CI","name":"check","status":"COMPLETED","conclusion":"SUCCESS","startedAt":"2027-01-02T09:00:00Z"},
  {"workflowName":"CI","name":"check","status":"COMPLETED","conclusion":"CANCELLED","startedAt":"2027-01-02T10:00:00Z"},
  {"workflowName":"CI","name":"test","status":"IN_PROGRESS","conclusion":""}]},
{"number":4,"title":"Pending","author":{"login":"bob"},"state":"OPEN",
 "statusCheckRollup":[
  {"workflowName":"CI","name":"check","status":"COMPLETED","conclusion":"SUCCESS"},
  {"context":"deploy","state":"PENDING"}]},
{"number":5,"title":"No checks","author":{"login":"alice"},"state":"MERGED","statusCheckRollup":[]},
{"number":6,"title":"Status rerun","author":{"login":"carol"},"state":"CLOSED",
 "statusCheckRollup":[
  {"context":"deploy","state":"ERROR","startedAt":"2027-01-02T09:00:00Z"},
  {"context":"deploy","state":"SUCCESS","startedAt":"2027-01-02T10:00:00Z"}]}
]`

func TestPullRequestList(t *testing.T) {
	setupReview(t)
	home := os.Getenv("HOME")
	writeFile(t, home+"/prs", listedPRs)
	want := "#  CI  STATE   AUTHOR  TITLE\n" +
		"1  ✅          alice   Passing\n" +
		"2  ✅  draft   bob     Rerun passed\n" +
		"3  ❌          alice   Rerun failed\n" +
		"4  ⏳          bob     Pending\n" +
		"5      merged  alice   No checks\n" +
		"6  ✅  closed  carol   Status rerun\n"
	checkEqual(t, runCLI(t, 0, "", "pr", "list").out, want)
	checkEqual(t, runCLI(t, 0, "", "pr", "list", "--all").out, want)
	checkEqual(t, readFile(t, home+"/requests"),
		"pr list --state open --limit 1000 --json "+prFields+"\n"+
			"pr list --state all --limit 100 --json "+prFields+"\n")
}

func TestPullRequestPicker(t *testing.T) {
	for _, tc := range []struct{ flag, query, empty string }{
		{"", "", ""},
		{"--mine", " --author @me", " authored by you"},
		{"--review-requested", " --search review-requested:@me", " awaiting your review"},
	} {
		t.Run("pr"+tc.flag, func(t *testing.T) {
			review := setupReview(t) + "23"
			home := os.Getenv("HOME")
			args := strings.Fields("pr " + tc.flag)
			writeFile(t, home+"/prs", "[]")
			got := runCLI(t, 1, "", args...)
			checkEqual(t, got.err, "my pr: no open pull requests"+tc.empty+"\n")
			checkAbsent(t, home+"/candidates", ".worktrees")
			writeFile(t, home+"/prs", `[{"number":1,"title":"First","author":{"login":"alice"},"state":"OPEN"},
{"number":23,"title":"Title with spaces","author":{"login":"bob"},"isDraft":true,"state":"OPEN",
 "url":"https://example.org/23",
 "statusCheckRollup":[{"workflowName":"CI","name":"check","status":"COMPLETED","conclusion":"FAILURE"}]}]`)
			runCLI(t, 130, "", args...)
			checkAbsent(t, ".worktrees")
			row := "23\t23  ❌  draft  bob     Title with spaces"
			checkEqual(t, readFile(t, home+"/candidates"), "1\t1              alice   First\n"+row+"\n")
			checkContains(t, readFile(t, home+"/args"),
				"--header\nEnter: review   Ctrl-V: preview   Ctrl-O: open   Ctrl-Y: copy URL\n",
				"--expect\nctrl-o,ctrl-y\n", "ctrl-v:toggle-preview\n",
				"--preview\ngh pr view {1}; gh pr checks {1}\n")
			writeFile(t, home+"/selection", "ctrl-o\n"+row+"\n")
			runCLI(t, 0, "", args...)
			checkContains(t, readFile(t, home+"/requests"), "pr view 23 --web\n")
			writeFile(t, home+"/selection", "ctrl-y\n"+row+"\n")
			runCLI(t, 0, "", args...)
			checkEqual(t, readFile(t, home+"/clipboard"), "https://example.org/23")
			checkAbsent(t, ".worktrees")
			writeFile(t, home+"/selection", "\n"+row+"\n")
			checkEqual(t, runCLI(t, 0, "", args...).out, review+"\n")
			checkContains(t, readFile(t, home+"/requests"),
				"pr list --state open"+tc.query+" --limit 1000 --json "+prFields+"\n")
		})
	}
}

func TestPullRequestOpen(t *testing.T) {
	review := setupReview(t) + "42"
	home := os.Getenv("HOME")
	requests := home + "/requests"
	writeFile(t, home+"/prs", `[{"number":23,"title":"Other","author":{"login":"bob"},"state":"OPEN"}]`)
	row := "23\t23             bob     Other"

	myPR(t, "open", "7")
	myPR(t, "open")
	checkEqual(t, readFile(t, requests), "pr view 7 --web\npr view --web\n")
	checkAbsent(t, home+"/candidates")

	writeFile(t, home+"/view-error", "HTTP 401: Bad credentials\n")
	checkEqual(t, runCLI(t, 1, "", "pr", "open").err, "HTTP 401: Bad credentials\n")
	checkAbsent(t, home+"/candidates")

	writeFile(t, home+"/view-error", "no pull requests found for branch \"master\"\n")
	writeFile(t, home+"/selection", "\n"+row+"\n")
	checkEqual(t, runCLI(t, 0, "", "pr", "open").err, "")
	checkEqual(t, readFile(t, home+"/candidates"), row+"\n")
	checkContains(t, readFile(t, home+"/args"), "--header\nEnter: open   Ctrl-V: preview   Ctrl-Y: copy URL\n")
	checkContains(t, readFile(t, requests), "pr view --web\npr list --state open", "pr view 23 --web\n")

	myPR(t, "42")
	t.Chdir(review)
	writeFile(t, requests, "")
	myPR(t, "open")
	checkEqual(t, readFile(t, requests), "pr view 42 --web\n")

	t.Chdir(wt(t, "feature"))
	gitRun(t, "checkout", "-q", "--detach")
	writeFile(t, requests, "")
	myPR(t, "open")
	checkEqual(t, readFile(t, requests), "pr list --state open --limit 1000 --json "+prFields+"\npr view 23 --web\n")
	runCLI(t, 1, "", "pr", "open", "../42")
}

func TestPullRequestTmux(t *testing.T) {
	m := setupTmuxShop(t)
	t.Chdir("shop")
	stubReviews(t)
	review := m.home + "/shop/.worktrees/pr-42"
	m.client("shop@pr-42", "my", "pr", "-t", "42")
	checkEqual(t, m.worktree("shop@pr-42"), review)
	m.waitFor(review, "display-message", "-pt", "shop@pr-42", "#{pane_current_path}")
	m.cmd("detach-client", "-s", "shop@pr-42")
	m.cmd("new-session", "-d", "-s", "source", "bash", "--noprofile", "--norc", "-i")
	m.client("source", "tmux", "attach-session", "-t", "source")
	m.cmd("send-keys", "-t", "source:", `eval "$(my init bash)"; my pr --tmux 42`, "Enter")
	m.waitClient("shop@pr-42")
	checkEqual(t, m.cmd("list-sessions", "-F", "#{session_name}"), "shop@pr-42\nsource")
	checkEqual(t, readFile(t, m.home+"/requests"), "pr checkout 42 --detach --worktree "+review+"\n")
}

func TestPullRequestRejectsInvalidRequests(t *testing.T) {
	root := setupReview(t)
	home := os.Getenv("HOME")
	for _, args := range []string{
		"-m -r", "--mine 42", "42 --review-requested", "1 2", "open 1 2", "list 1",
		"-t --ls 42", "-t --git-status 42",
	} {
		runCLI(t, 2, "", append([]string{"pr"}, strings.Fields(args)...)...)
	}
	wt(t, "pr-42")
	mkdir(t, root+"3")
	linkPath(t, home, root+"4")
	for _, number := range []string{"../42", "42", "3", "4"} {
		runCLI(t, 1, "", "pr", number)
	}
	checkAbsent(t, home+"/requests")
	checkEqual(t, gitRun(t, "-C", root+"42", "branch", "--show-current"), "pr-42")
	writeFile(t, home+"/fail", "")
	runCLI(t, 9, "", "pr", "23", "-c")
	checkAbsent(t, root+"23")
}
