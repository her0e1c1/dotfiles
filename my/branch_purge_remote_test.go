package main

import (
	"strings"
	"testing"

	"github.com/google/go-cmp/cmp"
)

func TestRemoteTargets(t *testing.T) {
	const repo = "me/app"
	closed := func(name, oid string) pullRequest {
		pr := pullRequest{Head: name, OID: oid}
		pr.Repo.NameWithOwner = repo
		return pr
	}
	fork := closed("fork", "abc")
	fork.Repo.NameWithOwner = "someone/app"
	prs := []pullRequest{
		closed("main", "abc"), closed("base", "abc"), closed("review", "abc"), fork,
		closed("reused", "old"), closed("topic/one", "abc"), closed("topic/one", "abc"),
		closed("topic/two", "old"), closed("topic/two", "new"), closed("tag", "abc"),
	}
	refs := "abc\trefs/heads/main\nabc\trefs/heads/base\nabc\trefs/heads/review\nabc\trefs/heads/fork\n" +
		"new\trefs/heads/reused\nabc\trefs/heads/topic/one\nnew\trefs/heads/topic/two\nabc\trefs/tags/tag"
	keep, err := branchesToKeep("main", []pullRequest{{Head: "review", Base: "base"}})
	if err != nil {
		t.Fatal(err)
	}
	got := matchingHeads(repo, prs, keep, refs)
	want := []remoteHead{{"topic/one", "abc"}, {"topic/two", "new"}}
	if diff := cmp.Diff(want, got, cmp.AllowUnexported(remoteHead{})); diff != "" {
		t.Fatal(diff)
	}
}

func TestBranchesToKeepRequireCompleteOpenPRs(t *testing.T) {
	fullPage := make([]pullRequest, pullRequestLimit)
	for i := range fullPage {
		fullPage[i] = pullRequest{Head: "topic", Base: "main"}
	}
	for _, prs := range [][]pullRequest{
		{{Head: "topic"}}, {{Base: "main"}}, fullPage,
	} {
		if _, err := branchesToKeep("main", prs); err == nil {
			t.Error("accepted an incomplete list of open pull requests")
		}
	}
}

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
		got := runCLI(t, 0, input, "br", "purge", "-r")
		checkEqual(t, got.out, "origin/finished\norigin/other\n2 remote branch(es) matched.\n")
		checkEqual(t, remoteRefs(t), before)
	}
	writeFile(t, home+"/next", `[{"headRefName":"new","baseRefName":"finished"}]`)
	runCLI(t, 0, "Y\n", "branch", "purge", "--remote")
	checkEqual(t, remoteRefs(t), "refs/heads/finished\nrefs/heads/master\nrefs/tags/finished")
	empty := runCLI(t, 0, "", "br", "purge", "-r")
	checkEqual(t, empty.out, "0 remote branch(es) matched.\n")
	checkEqual(t, empty.err, "")
	writeFile(t, home+"/open", "[]")
	runCLI(t, 0, "", "br", "purge", "-ry")
	checkEqual(t, remoteRefs(t), "refs/heads/master\nrefs/tags/finished")
}

func TestBranchPurgeRequiresCompletePRs(t *testing.T) {
	for _, tc := range []struct {
		name  string
		setup func(*testing.T) string
		args  []string
	}{
		{"local", setupPurge, []string{"br", "purge", "-y"}},
		{"remote", setupRemotePurge, []string{"br", "purge", "-yr"}},
	} {
		t.Run(tc.name, func(t *testing.T) {
			home := tc.setup(t)
			local, remote := gitRun(t, "show-ref", "--heads"), remoteRefs(t)
			movePath(t, home+"/open", home+"/hidden")
			runCLI(t, 1, "", tc.args...)
			const entry = `{"headRefName":"topic","baseRefName":"master"}`
			writeFile(t, home+"/open", "["+strings.Repeat(entry+",", pullRequestLimit-1)+entry+"]")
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
	checkContains(t, runCLI(t, 1, "", "br", "purge", "-ry").err, "single push URL")
	checkEqual(t, remoteRefs(t), before)
}

func TestBranchPurgeRemoteProtectsConcurrentPush(t *testing.T) {
	setupRemotePurge(t)
	gitRun(t, "commit", "-qm", "second", "--allow-empty")
	wrapGit(t, `"$REAL_GIT" "$@" || exit
if [[ $1 == ls-remote ]]; then "$REAL_GIT" push -q origin HEAD:refs/heads/finished; fi`)
	runCLI(t, 1, "", "br", "purge", "-ry")
	checkEqual(t, gitRun(t, "-C", "../origin.git", "rev-parse", "refs/heads/finished"), gitRun(t, "rev-parse", "HEAD"))
}
