package main

import (
	"fmt"
	"strings"
	"unicode"
	"unicode/utf8"

	"github.com/spf13/cobra"
)

func pathCommand() *cobra.Command {
	return &cobra.Command{
		Use:   "path [--] <line-before-cursor>",
		Short: "Pick paths for Ctrl-T" + multiSelectHelp,
		Long: `Use Tab to select multiple paths in fzf for Ctrl-T.
Print the preserved prefix and selected paths separated by NUL.`,
		Args: cobra.ExactArgs(1),
		RunE: func(cmd *cobra.Command, args []string) error {
			prefix, query := pathQuery(args[0])
			paths, err := pickPaths(cmd.Context(), query)
			if err != nil {
				return err
			}
			_, err = fmt.Print(prefix, "\x00", string(paths))
			return err
		},
	}
}

func pathQuery(line string) (string, string) {
	start := 0
	escaped := false
	for i, char := range line {
		switch {
		case escaped:
			escaped = false
		case char == '\\':
			escaped = true
		case unicode.IsSpace(char), strings.ContainsRune("=<>|;&(", char):
			start = i + utf8.RuneLen(char)
		}
	}
	if strings.HasPrefix(line[start:], "./") {
		start += 2
	}
	return line[:start], strings.ReplaceAll(line[start:], `\`, "")
}
