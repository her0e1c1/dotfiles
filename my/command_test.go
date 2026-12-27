package main

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"testing"
)

func TestCanceledCommandContext(t *testing.T) {
	bin := t.TempDir()
	for _, name := range []string{"git", "fzf", "rg"} {
		if err := os.Symlink("/usr/bin/false", filepath.Join(bin, name)); err != nil {
			t.Fatal(err)
		}
	}
	t.Setenv("PATH", bin)
	ctx, cancel := context.WithCancel(t.Context())
	cancel()
	for _, args := range [][]string{
		{"branch", "list"},
		{"branch", "switch"},
		{"path", "query"},
		{"grep", "query"},
		{"ip", "local"},
		{"port", "find", "3000"},
		{"proxy", "bastion"},
	} {
		root := newCommand()
		root.SetArgs(args)
		if err := root.ExecuteContext(ctx); !errors.Is(err, context.Canceled) {
			t.Errorf("my %v returned %v, want context.Canceled", args, err)
		}
	}
}
