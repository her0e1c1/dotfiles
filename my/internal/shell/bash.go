package shell

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"io"
	"os"
	"os/exec"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/process"
)

type bash struct{ script io.Writer }

func (s *bash) Enabled() bool { return s.script != nil }

func (s *bash) ChangeDirectory(ctx context.Context, path string) error {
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

func (s *bash) ClearHistory() error {
	return s.writeScript("builtin history -c")
}

func (s *bash) SetReadline(left, right string) error {
	return s.writeScript("READLINE_LINE=" + Quote(left) +
		"\nREADLINE_POINT=${#READLINE_LINE}\nREADLINE_LINE+=" + Quote(right))
}

func (s *bash) Edit(ctx context.Context, dir string, args ...string) error {
	name := cmp.Or(os.Getenv("EDITOR"), "vi")
	if err := ctx.Err(); err != nil {
		return err
	}
	if !s.Enabled() {
		cmd := process.Command(ctx, name, args...)
		cmd.Dir, cmd.Stdin, cmd.Stdout = dir, os.Stdin, os.Stdout
		return cmd.Run()
	}
	path, err := exec.LookPath(name)
	if err != nil {
		return err
	}
	script := AppendWords("command -- "+Quote(path)+" ", args, Quote)
	if dir != "" {
		script = "(builtin cd -- " + Quote(dir) + " && " + script + ")"
	}
	return s.writeScript(script)
}

func (s *bash) writeScript(script string) error {
	if !s.Enabled() {
		return errors.New("Bash script output is disabled")
	}
	if strings.IndexByte(script, 0) >= 0 {
		return errors.New("Bash script contains a NUL byte")
	}
	_, err := fmt.Fprintln(s.script, script)
	return err
}
