package fzf

import (
	"context"
	"slices"
	"strings"
)

func PickPath(ctx context.Context, paths []string, label string, words []string, options ...string) (string, error) {
	if len(paths) == 0 {
		return "", ErrNoHistory
	}
	args := []string{
		"--prompt", label + " > ", "--query", strings.Join(words, " "),
		"--scheme=path", "--tiebreak=pathname,index", "--keep-right", "--filepath-word",
	}
	return PickLine(ctx, paths, slices.Concat(args, options)...)
}
