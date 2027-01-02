package open

import (
	"errors"
	"fmt"
	"io"
	"strings"
	"unicode"
	"unicode/utf8"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"github.com/spf13/cobra"
)

func listCommand(pick fzf.Picker, sh shell.Shell) *cobra.Command {
	var selectPaths, insert bool
	cmd := &cobra.Command{
		Use:   "list",
		Short: "List files and directories offered by my open" + fzf.MultiSelectHelp,
		Long: `Print the same paths as my open, with recent files first.
Use --pick and Tab to select multiple paths in fzf.
In a Bash bind -x binding, use my open list --insert to replace the word before the cursor.
This searches local paths with fzf, including hidden entries, or reads paths from stdin.`,
		Args: cobra.NoArgs,
		RunE: func(cmd *cobra.Command, args []string) error {
			ctx := cmd.Context()
			if insert {
				prefix, query := pathQuery(args[0])
				paths, err := pick.Walk(ctx, query)
				if err != nil || len(paths) == 0 {
					return err
				}
				return sh.SetReadline(shell.AppendWords(prefix, paths, shell.EscapePath), args[1])
			}
			if selectPaths {
				menu := fzf.Paths("Path", "print", nil)
				menu.Multi = true
				selected, err := pickPaths(ctx, pick, menu)
				if err != nil {
					return err
				}
				_, err = fmt.Fprintln(cmd.OutOrStdout(), selected)
				return err
			}
			rows, stop, err := streamCandidates(ctx)
			if err != nil {
				return err
			}
			_, err = io.Copy(cmd.OutOrStdout(), rows)
			return errors.Join(err, stop())
		},
	}
	cmd.Flags().BoolVar(&selectPaths, "pick", false, "Print only paths selected in fzf")
	shell.WithReadline(sh, cmd, &insert)
	cmd.MarkFlagsMutuallyExclusive("pick", "insert")
	return cmd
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
