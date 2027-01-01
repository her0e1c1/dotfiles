package branch

import (
	"testing"

	"github.com/google/go-cmp/cmp"
	"github.com/her0e1c1/dotfiles/my/internal/github"
)

func TestRemoteTargets(t *testing.T) {
	const repo = "me/app"
	closed := func(name, oid string) github.PullRequest {
		pr := github.PullRequest{Head: name, HeadOID: oid}
		pr.HeadRepository.NameWithOwner = repo
		return pr
	}
	fork := closed("fork", "abc")
	fork.HeadRepository.NameWithOwner = "someone/app"
	prs := []github.PullRequest{
		closed("main", "abc"), closed("base", "abc"), closed("review", "abc"), fork,
		closed("reused", "old"), closed("topic/one", "abc"), closed("topic/one", "abc"),
		closed("topic/two", "old"), closed("topic/two", "new"), closed("tag", "abc"),
	}
	refs := "abc\trefs/heads/main\nabc\trefs/heads/base\nabc\trefs/heads/review\nabc\trefs/heads/fork\n" +
		"new\trefs/heads/reused\nabc\trefs/heads/topic/one\nnew\trefs/heads/topic/two\nabc\trefs/tags/tag"
	keep, err := branchesToKeep("main", []github.PullRequest{{Head: "review", Base: "base"}})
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
	fullPage := make([]github.PullRequest, github.PullRequestLimit)
	for i := range fullPage {
		fullPage[i] = github.PullRequest{Head: "topic", Base: "main"}
	}
	for _, prs := range [][]github.PullRequest{
		{{Head: "topic"}}, {{Base: "main"}}, fullPage,
	} {
		if _, err := branchesToKeep("main", prs); err == nil {
			t.Error("accepted an incomplete list of open pull requests")
		}
	}
}
