package shell

import (
	"cmp"
	"context"
	"errors"
	"io"
	"os"
	"regexp"
	"runtime"
	"slices"
	"strconv"
	"strings"
	"unicode"
	"unicode/utf8"

	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

type Shell interface {
	Enabled() bool
	Run(ctx context.Context, name string, args ...string) error
	ChangeDirectory(ctx context.Context, path string) error
	Edit(ctx context.Context, args ...string) error
	SetReadline(left, right string) error
	ClearHistory() error
}

func New(script io.Writer) Shell { return &bash{script: script} }

func NeedsEscape(word string) bool { return pathSpecials.MatchString(word) }

type directoryOutputKey struct{}

func WithDirectoryOutput(cmd *cobra.Command, actions ...string) *cobra.Command {
	add := func(c *cobra.Command) {
		list := c.Flags().Bool("ls", false, "Run ls after changing directories in Bash")
		status := c.Flags().Bool("git-status", false, "Show git status --short --branch after entering a worktree in Bash")
		c.PreRun = func(cmd *cobra.Command, _ []string) {
			var flags string
			if *list {
				flags += " --ls"
			}
			if *status {
				flags += " --git-status"
			}
			if flags != "" {
				cmd.SetContext(context.WithValue(cmd.Context(), directoryOutputKey{}, flags))
			}
		}
	}
	add(cmd)
	for _, child := range cmd.Commands() {
		if slices.Contains(actions, child.Name()) {
			add(child)
		}
	}
	return cmd
}

func Quote(word string) string {
	return "'" + strings.ReplaceAll(word, "'", `'\''`) + "'"
}

func WithReadline(sh Shell, cmd *cobra.Command, insert *bool) *cobra.Command {
	cmd.Flags().BoolVar(insert, "insert", false, "Edit the current line from a Bash bind -x binding")
	validate, run := cmd.Args, cmd.RunE
	cmd.Args = func(cmd *cobra.Command, args []string) error {
		if *insert {
			if !sh.Enabled() {
				return errors.New("--insert requires my init bash")
			}
			return cobra.NoArgs(cmd, args)
		}
		if validate != nil {
			return validate(cmd, args)
		}
		return nil
	}
	cmd.RunE = func(cmd *cobra.Command, args []string) error {
		if *insert {
			parts, err := readlineParts()
			if err != nil {
				return err
			}
			args = parts
		}
		return run(cmd, args)
	}
	return cmd
}

func readlineParts() ([]string, error) {
	line, ok := os.LookupEnv("READLINE_LINE")
	point, err := strconv.Atoi(os.Getenv("READLINE_POINT"))
	if !ok || err != nil || point < 0 {
		return nil, errors.New("--insert requires a Bash bind -x binding with a valid Readline cursor")
	}
	locale := cmp.Or(os.Getenv("LC_ALL"), os.Getenv("LC_CTYPE"), os.Getenv("LANG"))
	offset := 0
	for range point {
		if offset == len(line) {
			return nil, errors.New("READLINE_POINT exceeds the input length")
		}
		if locale == "C" || locale == "POSIX" {
			offset++
		} else {
			_, size := utf8.DecodeRuneInString(line[offset:])
			offset += size
		}
	}
	return []string{line[:offset], line[offset:]}, nil
}

var pathSpecials = regexp.MustCompile(`[^a-zA-Z0-9_./+:@%,\x{80}-\x{10FFFF}-]`)

func escapePath(path string) string {
	if strings.ContainsFunc(path, unicode.IsControl) {
		return Quote(path)
	}
	return pathSpecials.ReplaceAllString(path, `\$0`)
}

func AppendWords(prefix string, words []string, quote func(string) string) string {
	var line strings.Builder
	line.WriteString(prefix)
	for _, word := range words {
		line.WriteString(quote(word))
		line.WriteString(" ")
	}
	return line.String()
}

func OpenURL(ctx context.Context, address string) error {
	opener := "xdg-open"
	if process.HasCommand("wslview") {
		opener = "wslview"
	} else if runtime.GOOS == "darwin" {
		opener = "open"
	}
	return process.Run(ctx, opener, address)
}
