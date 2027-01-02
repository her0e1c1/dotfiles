package grep

import (
	"bufio"
	"context"
	"errors"
	"fmt"
	"io"
	"os"
	"os/exec"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/history"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/rg"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"github.com/spf13/cobra"
)

func Command(pick fzf.Picker, sh shell.Shell) *cobra.Command {
	return &cobra.Command{
		Use:     "grep [--] [pattern [path...]]",
		Aliases: []string{"f"},
		Short:   "Search with ripgrep and open the selected match in $EDITOR",
		Long: `Search with ripgrep and open the selected match in $EDITOR.
Search the given paths, or the current directory when none are given.`,
		RunE: func(cmd *cobra.Command, args []string) error {
			var pattern string
			paths := []string{"."}
			if len(args) == 0 {
				if _, err := fmt.Fprint(os.Stderr, "Enter search word: "); err != nil {
					return err
				}
				line, err := bufio.NewReader(os.Stdin).ReadString('\n')
				if err != nil && (err != io.EOF || line == "") {
					return err
				}
				pattern = strings.Trim(line, " \t\n")
			} else {
				pattern = args[0]
				if len(args) > 1 {
					paths = args[1:]
				}
			}
			return grep(cmd.Context(), pick, sh, pattern, paths)
		},
	}
}

func grep(ctx context.Context, pick fzf.Picker, sh shell.Shell, pattern string, paths []string) error {
	searchCtx, cancel := context.WithCancel(ctx)
	defer cancel()
	search := rg.Search(searchCtx, pattern, paths)
	matches, err := search.StdoutPipe()
	if err != nil {
		return err
	}
	if startErr := search.Start(); startErr != nil {
		return startErr
	}
	menu := fzf.NULPairs("Grep", "open")
	menu.ExitOnEmpty = true
	row, err := pick.Stream(ctx, matches, menu)
	cancel()
	searchErr := search.Wait()
	if fzf.Interrupted(err) {
		return process.ErrFailed
	}
	exit, failed := errors.AsType[*exec.ExitError](searchErr)
	if fzf.NoMatch(err) && failed && exit.ExitCode() == 2 {
		return rg.CheckPattern(ctx, pattern)
	}
	if err != nil {
		return err
	}
	path, line, err := grepLocation(row)
	if err != nil {
		return err
	}
	return history.OpenFile(ctx, sh, path, line)
}

func grepLocation(row string) (string, string, error) {
	path, match, found := strings.Cut(row, "\x00")
	line, _, ok := strings.Cut(match, ":")
	n, err := strconv.Atoi(line)
	if !found || path == "" || !ok || err != nil || n < 1 {
		return "", "", fzf.ErrSelection
	}
	return path, line, nil
}
