package system

import (
	"context"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/tmux"
)

func Version(ctx context.Context, name string) string {
	arg := "--version"
	switch name {
	case "go":
		arg = "version"
	case "tmux":
		return tmux.Version(ctx)
	case "ssh":
		arg = "-V"
	case "lsof":
		arg = "-v"
	}
	cmd := process.QuietCommand(ctx, name, arg)
	var stderr strings.Builder
	cmd.Stderr = &stderr
	output, err := cmd.Output()
	if err != nil {
		return ""
	}
	text := strings.TrimSpace(string(output))
	if text == "" {
		text = strings.TrimSpace(stderr.String())
	}
	if name == "lsof" {
		_, text, _ = strings.Cut(text, "revision:")
	}
	line, _, _ := strings.Cut(strings.TrimSpace(text), "\n")
	return line
}
