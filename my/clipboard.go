package main

import (
	"errors"
	"io"
	"os"

	"github.com/spf13/cobra"
	"golang.org/x/text/encoding/unicode"
	"golang.org/x/text/transform"
)

func copyCommand() *cobra.Command {
	return &cobra.Command{
		Use:   "copy [--] [arguments ...]",
		Short: "Copy standard input to the clipboard with pbcopy or clip.exe",
		RunE: func(_ *cobra.Command, args []string) error {
			return copyToClipboard(os.Stdin, args...)
		},
	}
}

func copyToClipboard(input io.Reader, args ...string) error {
	if hasCommand("pbcopy") {
		return runWithInput(input, "pbcopy", args...)
	}
	if hasCommand("clip.exe") {
		encoder := unicode.UTF16(unicode.LittleEndian, unicode.IgnoreBOM).NewEncoder()
		return runWithInput(transform.NewReader(input, encoder), "clip.exe", args...)
	}
	return errors.New("copy: pbcopy or clip.exe not found")
}
