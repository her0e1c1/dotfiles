package files

import (
	"context"
	"errors"
	"io"
	"os"
	"os/exec"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

func markdownCommand() *cobra.Command {
	return &cobra.Command{
		Use:   "md [--] [file-or-pattern]",
		Short: "Read a file in glow or pick a Markdown file in fzf",
		Args:  cobra.MaximumNArgs(1),
		Long: `Read an existing file in glow or pick a Markdown file in fzf.
A ripgrep pattern matches paths first. If exactly one path matches, open it.
Otherwise, include files whose contents match. Uppercase letters make the search case-sensitive.`,
		RunE: func(cmd *cobra.Command, args []string) error {
			ctx := cmd.Context()
			if len(args) > 0 && fsutil.RegularFile(args[0]) {
				return glow(ctx, args[0])
			}
			files, err := markdownCandidates(ctx, args)
			if err != nil {
				return err
			}
			selected, err := fzf.PickLine(ctx, files, "--select-1", "--exit-0", "--prompt", "Markdown > ")
			if err != nil {
				return err
			}
			return glow(ctx, selected)
		},
	}
}

func glow(ctx context.Context, file string) error {
	width, err := process.Output(ctx, "tput", "cols")
	if err != nil {
		return err
	}
	return process.Run(ctx, "glow", "--tui", "--width", width, "--", file)
}

func markdownCandidates(ctx context.Context, args []string) ([]string, error) {
	files, err := markdownMatches(ctx, nil, "--files", "--sort", "path", "--glob", "*.md")
	if err != nil || len(args) == 0 {
		return files, err
	}
	names, err := markdownMatches(ctx, strings.NewReader(strings.Join(files, "\n")), "--smart-case", "-e", args[0])
	if err != nil || len(names) == 1 || len(files) == 0 {
		return names, err
	}
	contents, err := markdownMatches(ctx, nil, "--files-with-matches", "--smart-case", "--glob", "*.md", "-e", args[0])
	if err != nil {
		return nil, err
	}
	matches := slices.Concat(names, contents)
	slices.Sort(matches)
	return slices.Compact(matches), nil
}

func markdownMatches(ctx context.Context, input io.Reader, args ...string) ([]string, error) {
	cmd := exec.CommandContext(ctx, "rg", args...)
	cmd.Stdin, cmd.Stderr = input, os.Stderr
	out, err := cmd.Output()
	exit, failed := errors.AsType[*exec.ExitError](err)
	if failed && (exit.ExitCode() == 1 || input == nil && exit.ExitCode() == 2) {
		err = nil
	}
	if err != nil || len(out) == 0 {
		return nil, err
	}
	return strings.Split(strings.TrimRight(string(out), "\n"), "\n"), nil
}
