package main

import (
	"context"
	"errors"
	"io"
	"os"
	"strings"

	"github.com/spf13/cobra"
	"golang.org/x/text/encoding/unicode"
	"golang.org/x/text/transform"
)

func copyCommand() *cobra.Command {
	return &cobra.Command{
		Use:     "copy [--] [arguments ...]",
		Aliases: []string{"cp"},
		Short:   "Copy standard input to the clipboard with pbcopy or clip.exe",
		RunE: func(cmd *cobra.Command, args []string) error {
			return copyToClipboard(cmd.Context(), os.Stdin, args...)
		},
	}
}

func copyPicked(ctx context.Context, rows, words []string) error {
	selected, err := pick(ctx, rows, "copy", words)
	if err != nil {
		return err
	}
	return copyToClipboard(ctx, strings.NewReader(selected[0]))
}

func copyToClipboard(ctx context.Context, input io.Reader, args ...string) error {
	if hasCommand("pbcopy") {
		return runWithInput(ctx, input, "pbcopy", args...)
	}
	if hasCommand("clip.exe") {
		encoder := unicode.UTF16(unicode.LittleEndian, unicode.IgnoreBOM).NewEncoder()
		return runWithInput(ctx, transform.NewReader(input, encoder), "clip.exe", args...)
	}
	return errors.New("copy: pbcopy or clip.exe not found")
}
