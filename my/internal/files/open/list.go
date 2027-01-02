package open

import (
	"context"
	"fmt"
	"io/fs"
	"path/filepath"
	"strings"
	"unicode"
	"unicode/utf8"

	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

func listCommand(pick picker.Picker, sh shell.Shell) *cobra.Command {
	var selectPaths, insert bool
	cmd := &cobra.Command{
		Use:   "list",
		Short: "List files and directories below the current directory" + picker.MultiSelectHelp,
		Long: `Print paths below the current directory, including hidden entries.
Skip .git and node_modules directories. Use --pick and Tab to select multiple paths in fzf.
In a Bash bind -x binding, use my open list --insert to replace the word before the cursor.`,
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
			paths, err := listPaths(ctx)
			if err != nil || len(paths) == 0 {
				return err
			}
			if selectPaths {
				paths, err = pick.Many(ctx, paths, picker.Records("Path", "print"))
				if err != nil {
					return err
				}
			}
			_, err = fmt.Fprintln(cmd.OutOrStdout(), strings.Join(paths, "\n"))
			return err
		},
	}
	cmd.Flags().BoolVar(&selectPaths, "pick", false, "Print only paths selected in fzf")
	shell.WithReadline(sh, cmd, &insert)
	cmd.MarkFlagsMutuallyExclusive("pick", "insert")
	return cmd
}

func listPaths(ctx context.Context) ([]string, error) {
	var paths []string
	err := filepath.WalkDir(".", func(path string, entry fs.DirEntry, err error) error {
		if ctx.Err() != nil {
			return ctx.Err()
		}
		if err != nil || path == "." {
			return err
		}
		if entry.IsDir() {
			if entry.Name() == ".git" || entry.Name() == "node_modules" {
				return filepath.SkipDir
			}
			path += "/"
		} else if !entry.Type().IsRegular() && entry.Type()&fs.ModeSymlink == 0 {
			return nil
		}
		paths = append(paths, path)
		return nil
	})
	return paths, err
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
