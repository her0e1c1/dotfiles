package files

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

	"github.com/her0e1c1/dotfiles/my/internal/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

func grepCommand() *cobra.Command {
	return &cobra.Command{
		Use:     "grep [--] [pattern]",
		Aliases: []string{"f"},
		Short:   "Search here with ripgrep and open the selected match in $EDITOR",
		RunE: func(cmd *cobra.Command, args []string) error {
			var pattern string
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
			}
			return grep(cmd.Context(), pattern)
		},
	}
}

func grep(ctx context.Context, pattern string) error {
	searchCtx, cancel := context.WithCancel(ctx)
	defer cancel()
	search := exec.CommandContext(searchCtx, "rg", "--hidden", "--glob", "!.git",
		"--line-number", "--null", "-e", pattern, ".")
	search.Stderr = os.Stderr
	matches, err := search.StdoutPipe()
	if err != nil {
		return err
	}
	if startErr := search.Start(); startErr != nil {
		return startErr
	}
	picker := exec.CommandContext(ctx, "fzf", "--exit-0", "--delimiter", `\x00`,
		"--with-nth", "{1}:{2}", "--prompt", "Grep > ")
	picker.Stdin, picker.Stderr = matches, os.Stderr
	row, err := picker.Output()
	cancel()
	searchErr := search.Wait()
	if picker.ProcessState.ExitCode() == process.InterruptExit {
		return process.ErrFailed
	}
	exit, failed := errors.AsType[*exec.ExitError](searchErr)
	if picker.ProcessState.ExitCode() == 1 && failed && exit.ExitCode() == 2 {
		return exec.CommandContext(ctx, "rg", "-e", pattern, "-").Run()
	}
	if err != nil {
		return err
	}
	path, line, err := grepLocation(string(row))
	if err != nil {
		return err
	}
	return history.OpenFile(ctx, path, line)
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
