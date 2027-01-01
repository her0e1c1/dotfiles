package shell

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"io"
	"os"
	"os/exec"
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

type Session struct{ Script io.Writer }

func (s Session) Enabled() bool { return s.Script != nil }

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

func (s Session) ChangeDirectory(ctx context.Context, path string) error {
	if !s.Enabled() {
		_, err := fmt.Println(path)
		return err
	}
	script := "builtin cd -- " + Quote(path)
	if flags, ok := ctx.Value(directoryOutputKey{}).(string); ok {
		script += ` && "$__my_bin" --after-cd` + flags
	}
	return s.writeScript(script)
}

func (s Session) ClearHistory() error {
	return s.writeScript("builtin history -c")
}

func (s Session) SetReadline(left, right string) error {
	return s.writeScript("READLINE_LINE=" + Quote(left) +
		"\nREADLINE_POINT=${#READLINE_LINE}\nREADLINE_LINE+=" + Quote(right))
}

func Quote(word string) string {
	return "'" + strings.ReplaceAll(word, "'", `'\''`) + "'"
}

func (s Session) WithReadline(cmd *cobra.Command, insert *bool) *cobra.Command {
	cmd.Flags().BoolVar(insert, "insert", false, "Edit the current line from a Bash bind -x binding")
	validate, run := cmd.Args, cmd.RunE
	cmd.Args = func(cmd *cobra.Command, args []string) error {
		if *insert {
			if !s.Enabled() {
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

func (s Session) Edit(ctx context.Context, args ...string) error {
	editor := cmp.Or(os.Getenv("EDITOR"), "vi")
	if !s.Enabled() {
		return process.Run(ctx, editor, args...)
	}
	path, err := exec.LookPath(editor)
	if err != nil {
		return err
	}
	return s.writeScript(AppendWords("command -- "+Quote(path)+" ", args, Quote))
}

func (s Session) writeScript(script string) error {
	if !s.Enabled() {
		return errors.New("Bash script output is disabled")
	}
	if strings.IndexByte(script, 0) >= 0 {
		return errors.New("Bash script contains a NUL byte")
	}
	_, err := fmt.Fprintln(s.Script, script)
	return err
}
