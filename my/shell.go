package main

import (
	"errors"
	"fmt"
	"os"
	"regexp"
	"strings"
	"unicode"

	"github.com/spf13/cobra"
)

var shell *os.File

func changeDirectory(path string, list bool) error {
	if shell == nil {
		_, err := fmt.Println(path)
		return err
	}
	if list {
		return shellAction("cd", path)
	}
	return shellAction("cd-quiet", path)
}

func shellAction(action string, args ...string) error {
	for _, arg := range args {
		if strings.IndexByte(arg, 0) >= 0 {
			return errors.New("shell action contains a NUL byte")
		}
	}
	fields := append([]string{action}, args...)
	_, err := fmt.Fprint(shell, strings.Join(fields, "\x00"), "\x00")
	return err
}

func shellQuote(word string) string {
	return "'" + strings.ReplaceAll(word, "'", `'\''`) + "'"
}

func withReadline(cmd *cobra.Command, insert *bool) *cobra.Command {
	const lineParts = 2
	cmd.Flags().BoolVar(insert, "insert", false, "Update the text on each side of the cursor via my_readline")
	validate := cmd.Args
	cmd.Args = func(cmd *cobra.Command, args []string) error {
		if *insert {
			if shell == nil {
				return errors.New("--insert requires my init bash")
			}
			return cobra.ExactArgs(lineParts)(cmd, args)
		}
		if validate != nil {
			return validate(cmd, args)
		}
		return nil
	}
	return cmd
}

var pathSpecials = regexp.MustCompile(`[^a-zA-Z0-9_./+:@%,\x{80}-\x{10FFFF}-]`)

func escapePath(path string) string {
	if strings.ContainsFunc(path, unicode.IsControl) {
		return shellQuote(path)
	}
	return pathSpecials.ReplaceAllString(path, `\$0`)
}

func appendShellWords(prefix string, words []string, quote func(string) string) string {
	var line strings.Builder
	line.WriteString(prefix)
	for _, word := range words {
		line.WriteString(quote(word))
		line.WriteString(" ")
	}
	return line.String()
}
