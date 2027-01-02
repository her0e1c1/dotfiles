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

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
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

func (s *bash) Edit(ctx context.Context, args ...string) error {
	return s.run(ctx, cmp.Or(os.Getenv("EDITOR"), "vi"), args...)
}

func (s *bash) run(ctx context.Context, name string, args ...string) error {
	if err := ctx.Err(); err != nil {
		return err
	}
	if !s.Enabled() {
		return process.Run(ctx, name, args...)
	}
	path, err := exec.LookPath(name)
	if err != nil {
		return err
	}
	return s.writeScript(AppendWords("command -- "+Quote(path)+" ", args, Quote))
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

func Run(ctx context.Context, line string) error { return process.Run(ctx, "bash", "-c", line) }

func Output(ctx context.Context, command string) (string, error) {
	return process.Output(ctx, "bash", "-o", "pipefail", "-c", command)
}
