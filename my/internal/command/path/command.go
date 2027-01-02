package pathcmd

import (
	"fmt"
	"strings"
	"unicode"
	"unicode/utf8"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"github.com/spf13/cobra"
)

func Command(pick fzf.Picker, sh shell.Shell) *cobra.Command {
	var insert bool
	return shell.WithReadline(sh, &cobra.Command{
		Use:   "path [--] <line-before-cursor> | path --insert",
		Short: "Pick paths for the command line" + fzf.MultiSelectHelp,
		Long: `Use Tab to select multiple paths in fzf.
Print the preserved prefix and selected paths separated by NUL.
In a Bash bind -x binding, use my path --insert to replace the word before the cursor.`,
		Args: cobra.ExactArgs(1),
		RunE: func(cmd *cobra.Command, args []string) error {
			prefix, query := pathQuery(args[0])
			paths, err := pick.Walk(cmd.Context(), query)
			if err != nil {
				return err
			}
			if insert {
				if len(paths) == 0 {
					return nil
				}

				return sh.SetReadline(shell.AppendWords(prefix, paths, shell.EscapePath), args[1])
			}
			_, err = fmt.Print(strings.Join(append([]string{prefix}, paths...), "\x00"), "\x00")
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
