package main

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"log"
	"os"
	"strconv"
	"strings"

	"github.com/spf13/cobra"
)

func edit(ctx context.Context, args ...string) error {
	if shell != nil {
		return runInShell("__my_edit", args...)
	}
	return run(ctx, cmp.Or(os.Getenv("EDITOR"), "vi"), args...)
}

func openFile(ctx context.Context, path, line string) error {
	if !regularFile(path) {
		return fmt.Errorf("%s doesn't exist", path)
	}
	if err := recordVisit(path); err != nil {
		log.New(os.Stderr, "", 0).Print(err)
	}
	return edit(ctx, editorFileArgs(path, line)...)
}

func editorFileArgs(path, line string) []string {
	if editorOption(path) {
		path = "./" + path
	}
	if line == "" {
		return []string{path}
	}
	return []string{path, "+" + line}
}

func directory(path string) bool {
	info, err := os.Stat(path)
	return err == nil && info.IsDir()
}

func editorOption(arg string) bool {
	return strings.HasPrefix(arg, "-") || strings.HasPrefix(arg, "+")
}

func openCommand() *cobra.Command {
	const maxOpenArgs = 2
	return &cobra.Command{
		Use:     "open [--] file [line]",
		Aliases: []string{"o"},
		Short:   "Record an existing file and open it in $EDITOR at an optional line",
		Args:    cobra.RangeArgs(1, maxOpenArgs),
		RunE: func(cmd *cobra.Command, args []string) error {
			if len(args) == 1 {
				return openFile(cmd.Context(), args[0], "")
			}
			if n, err := strconv.ParseUint(args[1], 10, 64); err != nil || n == 0 {
				return errors.New("my open: line must be a positive integer")
			}
			return openFile(cmd.Context(), args[0], args[1])
		},
	}
}

func vimCommand() *cobra.Command {
	return &cobra.Command{
		Use:     "vim [--] [arguments ...]",
		Aliases: []string{"v"},
		Short:   "Pick a recent file, create or open a file, or pass arguments to $EDITOR",
		RunE: func(cmd *cobra.Command, args []string) error {
			ctx := cmd.Context()
			if len(args) == 0 {
				return openRecentFile(ctx, nil)
			}
			if len(args) > 1 || editorOption(args[0]) || directory(args[0]) {
				return edit(ctx, args...)
			}
			if !regularFile(args[0]) {
				if err := run(ctx, "touch", "--", args[0]); err != nil {
					return err
				}
			}
			return openFile(ctx, args[0], "")
		},
	}
}
