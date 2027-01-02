package git

import (
	"slices"
	"testing"
)

func TestParseRemoteBranches(t *testing.T) {
	refs := "abc\trefs/heads/main\nnew\trefs/heads/topic/two\nabc\trefs/tags/tag"
	want := []RemoteBranch{{Name: "main", Head: "abc"}, {Name: "topic/two", Head: "new"}}
	if got := parseRemoteBranches(refs); !slices.Equal(got, want) {
		t.Errorf("parseRemoteBranches() = %v, want %v", got, want)
	}
}
