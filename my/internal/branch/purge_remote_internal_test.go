package branch

import (
	"testing"

	"github.com/google/go-cmp/cmp"
	"github.com/her0e1c1/dotfiles/my/internal/git"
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
	fullPage := make([]pullRequest, git.PullRequestLimit)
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
