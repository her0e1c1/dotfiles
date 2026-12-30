package shell

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"regexp"
	"runtime"
	"strings"
	"syscall"
	"unicode"

	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

var shell *os.File

func Setup() {
	const shellFD = 3
	syscall.CloseOnExec(shellFD)
	shell = os.NewFile(shellFD, "my bash script")
}

func Enabled() bool { return shell != nil }

func NeedsEscape(word string) bool { return pathSpecials.MatchString(word) }

func ChangeDirectory(path string) error {
	if shell == nil {
		_, err := fmt.Println(path)
		return err
	}
	return writeScript("builtin cd -- " + Quote(path))
}

func ClearHistory() error {
	return writeScript("builtin history -c")
}

func SetReadline(left, right string) error {
	return writeScript("READLINE_LINE=" + Quote(left) +
		"\nREADLINE_POINT=${#READLINE_LINE}\nREADLINE_LINE+=" + Quote(right))
}

func writeScript(script string) error {
	if strings.IndexByte(script, 0) >= 0 {
		return errors.New("Bash script contains a NUL byte")
	}
	_, err := fmt.Fprintln(shell, script)
	return err
}

func Quote(word string) string {
	return "'" + strings.ReplaceAll(word, "'", `'\''`) + "'"
}

func WithReadline(cmd *cobra.Command, insert *bool) *cobra.Command {
	const lineParts = 2
	cmd.Flags().BoolVar(insert, "insert", false, "Update the text on each side of the cursor via my_readline")
	validate := cmd.Args
	cmd.Args = func(cmd *cobra.Command, args []string) error {
		if *insert {
			if shell == nil {
				return errors.New("--insert requires my init bash")
			}
			return cobra.ExactArgs(lineParts)(cmd, args)
		}
		if validate != nil {
			return validate(cmd, args)
		}
		return nil
	}
	return cmd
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

func Edit(ctx context.Context, args ...string) error {
	editor := cmp.Or(os.Getenv("EDITOR"), "vi")
	if !Enabled() {
		return process.Run(ctx, editor, args...)
	}
	path, err := exec.LookPath(editor)
	if err != nil {
		return err
	}
	return writeScript(AppendWords("command -- "+Quote(path)+" ", args, Quote))
}
