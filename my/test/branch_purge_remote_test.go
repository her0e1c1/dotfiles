package cli_test

import (
	"strings"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/github"
)

func setupRemotePurge(t *testing.T) string {
	t.Helper()
	home := setupOrigin(t)
	gitRun(t, "push", "-q", "origin", "HEAD:finished", "HEAD:other")
	gitRun(t, "tag", "finished")
	gitRun(t, "push", "-q", "origin", "refs/tags/finished")
	oid := gitRun(t, "rev-parse", "HEAD")
	pr := `{"headRepository":{"nameWithOwner":"me/app"},"headRefOid":"` + oid + `","headRefName":"`
	writeFile(t, home+"/closed", "["+pr+`finished"},`+pr+`other"}]`)
	writeFile(t, home+"/open", "[]")
	stub(t, "gh", `case "$*" in
"repo view $HOME/origin.git --json nameWithOwner,defaultBranchRef,url")
  echo '{"nameWithOwner":"me/app","defaultBranchRef":{"name":"master"},"url":"https://github.com/me/app"}' ;;
"pr list --repo https://github.com/me/app --state closed --author @me --limit 1000 --json `+
		`headRefName,headRefOid,headRepository")
  cat "$HOME/closed" ;;
"pr list --repo https://github.com/me/app --state open --limit 1000 --json headRefName,baseRefName")
  cat "$HOME/open" || exit
  [[ ! -e $HOME/next ]] || mv "$HOME/next" "$HOME/open" ;;
*) exit 2 ;;
esac`)
	return home
}

func remoteRefs(t *testing.T) string {
	t.Helper()
	return gitRun(t, "-C", "../origin.git", "for-each-ref", "--format=%(refname)")
}

func TestBranchPurgeRemote(t *testing.T) {
	home := setupRemotePurge(t)
	before := remoteRefs(t)
	for _, input := range []string{"n\n", "\n", ""} {
		got := runCLI(t, 0, input, "wt", "purge", "--remote")
		checkEqual(t, got.out, "origin/finished\norigin/other\n2 remote branch(es) matched.\n")
		checkEqual(t, remoteRefs(t), before)
	}
	writeFile(t, home+"/next", `[{"headRefName":"new","baseRefName":"finished"}]`)
	runCLI(t, 0, "Y\n", "worktree", "purge", "--remote")
	checkEqual(t, remoteRefs(t), "refs/heads/finished\nrefs/heads/master\nrefs/tags/finished")
	empty := runCLI(t, 0, "", "wt", "purge", "--remote")
	checkEqual(t, empty.out, "0 remote branch(es) matched.\n")
	checkEqual(t, empty.err, "")
	writeFile(t, home+"/open", "[]")
	runCLI(t, 0, "", "wt", "purge", "--remote", "-y")
	checkEqual(t, remoteRefs(t), "refs/heads/master\nrefs/tags/finished")
}

func TestBranchPurgeRequiresCompletePRs(t *testing.T) {
	for _, tc := range []struct {
		name  string
		setup func(*testing.T) string
		args  []string
	}{
		{"local", setupPurge, []string{"wt", "purge", "--branches", "-y"}},
		{"remote", setupRemotePurge, []string{"wt", "purge", "-y", "--remote"}},
	} {
		t.Run(tc.name, func(t *testing.T) {
			home := tc.setup(t)
			local, remote := gitRun(t, "show-ref", "--heads"), remoteRefs(t)
			movePath(t, home+"/open", home+"/hidden")
			runCLI(t, 1, "", tc.args...)
			const entry = `{"headRefName":"topic","baseRefName":"master"}`
			writeFile(t, home+"/open", "["+strings.Repeat(entry+",", github.PullRequestLimit-1)+entry+"]")
			runCLI(t, 1, "", tc.args...)
			checkEqual(t, gitRun(t, "show-ref", "--heads"), local)
			checkEqual(t, remoteRefs(t), remote)
		})
	}
}

func TestBranchPurgeRemoteRejectsMultipleURLs(t *testing.T) {
	home := setupRemotePurge(t)
	before := remoteRefs(t)
	for _, name := range []string{"/origin.git", "/second.git"} {
		gitRun(t, "remote", "set-url", "--add", "--push", "origin", home+name)
	}
	checkContains(t, runCLI(t, 1, "", "wt", "purge", "--remote", "-y").err, "single push URL")
	checkEqual(t, remoteRefs(t), before)
}

func TestBranchPurgeRemoteProtectsConcurrentPush(t *testing.T) {
	setupRemotePurge(t)
	gitRun(t, "commit", "-qm", "second", "--allow-empty")
	wrapGit(t, `"$REAL_GIT" "$@" || exit
if [[ $1 == ls-remote ]]; then "$REAL_GIT" push -q origin HEAD:refs/heads/finished; fi`)
	runCLI(t, 1, "", "wt", "purge", "--remote", "-y")
	checkEqual(t, gitRun(t, "-C", "../origin.git", "rev-parse", "refs/heads/finished"), gitRun(t, "rev-parse", "HEAD"))
}
