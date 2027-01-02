package open

import (
	"bufio"
	"context"
	"errors"
	"fmt"
	"io"
	"os"
	"os/exec"
	"slices"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

func grepCommand(pick picker.Picker, sh shell.Shell) *cobra.Command {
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

func grep(ctx context.Context, pick picker.Picker, sh shell.Shell, pattern string, paths []string) error {
	searchCtx, cancel := context.WithCancel(ctx)
	defer cancel()
	rgArgs := slices.Concat([]string{"--hidden", "--glob", "!.git", "--line-number", "--null", "-e", pattern, "--"}, paths)
	search := exec.CommandContext(searchCtx, "rg", rgArgs...)
	search.Stderr = os.Stderr
	matches, err := search.StdoutPipe()
	if err != nil {
		return err
	}
	if startErr := search.Start(); startErr != nil {
		return startErr
	}
	menu := picker.NULPairs("Grep", "open")
	menu.ExitOnEmpty = true
	row, err := pick.Stream(ctx, matches, menu)
	cancel()
	searchErr := search.Wait()
	if picker.Interrupted(err) {
		return process.ErrFailed
	}
	exit, failed := errors.AsType[*exec.ExitError](searchErr)
	if picker.NoMatch(err) && failed && exit.ExitCode() == 2 {
		return exec.CommandContext(ctx, "rg", "-e", pattern, "-").Run()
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
		return "", "", picker.ErrSelection
	}
	return path, line, nil
}
