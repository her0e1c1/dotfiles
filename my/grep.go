package main

import (
	"bufio"
	"context"
	"fmt"
	"io"
	"os"
	"os/exec"
	"strconv"
	"strings"

	"github.com/spf13/cobra"
)

func grepCommand() *cobra.Command {
	return &cobra.Command{
		Use:   "grep [--] [pattern]",
		Short: "Search here with ripgrep and open the selected match in $EDITOR",
		Args:  cobra.MaximumNArgs(1),
		RunE: func(_ *cobra.Command, args []string) error {
			var pattern string
			if len(args) == 0 {
				fmt.Fprint(os.Stderr, "Enter search word: ")
				line, err := bufio.NewReader(os.Stdin).ReadString('\n')
				if err != nil && (err != io.EOF || line == "") {
					return err
				}
				pattern = strings.TrimSuffix(line, "\n")
			} else {
				pattern = args[0]
			}
			return grep(pattern)
		},
	}
}

func grep(pattern string) error {
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	search := exec.CommandContext(ctx, "rg", "--hidden", "--glob", "!.git", "--line-number", "--null", "-e", pattern, ".")
	search.Stderr = os.Stderr
	matches, err := search.StdoutPipe()
	if err != nil {
		return err
	}
	if err := search.Start(); err != nil {
		return err
	}
	picker := exec.Command("fzf", "--exit-0", "--delimiter", `\x00`, "--with-nth", "{1}:{2}", "--prompt", "Grep > ")
	picker.Stdin, picker.Stderr = matches, os.Stderr
	row, err := picker.Output()
	cancel()
	if searchErr := search.Wait(); search.ProcessState.ExitCode() == 2 && picker.ProcessState.ExitCode() == 1 {
		return searchErr
	}
	if err != nil {
		return err
	}
	path, line, err := grepLocation(string(row))
	if err != nil {
		return err
	}
	return shellAction("open_file_at", path+"\n"+line)
}

func grepLocation(row string) (string, string, error) {
	path, match, found := strings.Cut(row, "\x00")
	line, _, ok := strings.Cut(match, ":")
	n, err := strconv.Atoi(line)
	if !found || path == "" || !ok || err != nil || n < 1 {
		return "", "", errSelection
	}
	return path, line, nil
}
