package main

import (
	"slices"
	"testing"
)

func TestLiveCommands(t *testing.T) {
	got := liveCommands("   98  echo 日本語\n   99* git status\n  100  42 items\n  101  echo 日本語\n")
	want := []string{"echo 日本語", "42 items", "git status"}
	if !slices.Equal(got, want) {
		t.Fatalf("got %q, want %q", got, want)
	}
}
