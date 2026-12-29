package main

import (
	"fmt"
	"strings"
	"unicode"
	"unicode/utf8"

	"github.com/spf13/cobra"
)

func pathCommand() *cobra.Command {
	var insert bool
	return withReadline(&cobra.Command{
		Use:   "path [--] <line-before-cursor>",
		Short: "Pick paths for the command line" + multiSelectHelp,
		Long: `Use Tab to select multiple paths in fzf.
Print the preserved prefix and selected paths separated by NUL.`,
		Args: cobra.ExactArgs(1),
		RunE: func(cmd *cobra.Command, args []string) error {
			prefix, query := pathQuery(args[0])
			paths, err := pickPaths(cmd.Context(), query)
			if err != nil {
				return err
			}
			if insert {
				if len(paths) == 0 {
					return nil
				}
				selected := strings.Split(strings.TrimSuffix(string(paths), "\x00"), "\x00")
				return shellAction("readline", appendShellWords(prefix, selected, escapePath), args[1])
			}
			_, err = fmt.Print(prefix, "\x00", string(paths))
			return err
		},
	}, &insert)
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
