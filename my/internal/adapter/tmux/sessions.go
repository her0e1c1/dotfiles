package tmux

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

func Enter(ctx context.Context, target string) error {
	action := "attach-session"
	if inside() {
		action = "switch-client"
	}
	return process.Run(ctx, "tmux", action, "-t", target)
}

func inside() bool {
	return os.Getenv("TMUX") != ""
}

func Version(ctx context.Context) string {
	version, err := process.QuietOutput(ctx, "tmux", "-V")
	if err != nil || version == "" {
		return ""
	}
	return version
}

func SessionPanes(ctx context.Context, format string) (string, error) {
	data, err := process.QuietOutput(ctx, "tmux", "list-panes", "-a", "-F", format)
	if exit, ok := errors.AsType[*exec.ExitError](err); ok {
		message := strings.TrimSpace(string(exit.Stderr))
		if message == "no current target" || strings.HasPrefix(message, "no server running on ") ||
			(strings.HasPrefix(message, "error connecting to ") && strings.HasSuffix(message, "(No such file or directory)")) {
			return "", nil
		}
		return "", fmt.Errorf("my tmux: %s", cmp.Or(message, exit.Error()))
	}
	return data, err
}

func CurrentSession(ctx context.Context) (string, error) {
	if pane := CurrentPane(); pane != "" {
		return process.Output(ctx, "tmux", "display-message", "-p", "-t", pane, "#{session_id}")
	}
	if inside() {
		return process.Output(ctx, "tmux", "display-message", "-p", "#{session_id}")
	}
	return "", nil
}

func SessionName(ctx context.Context) (string, error) {
	if !inside() {
		return "none", nil
	}
	args := []string{"display-message", "-p"}
	if pane := CurrentPane(); pane != "" {
		args = append(args, "-t", pane)
	}
	return process.QuietOutput(ctx, "tmux", append(args, "#{session_name}")...)
}

func KillSession(ctx context.Context, id, server string, detachedOnly bool) (string, error) {
	condition := "#{==:#{pid}," + server + "}"
	if detachedOnly {
		condition = "#{==:#{pid}:#{session_attached}," + server + ":0}"
	}
	return process.Output(ctx, "tmux", "if-shell", "-F", "-t", id+":", condition,
		"kill-session -t '"+id+"'", "display-message -p skipped")
}

func CurrentPane() string { return os.Getenv("TMUX_PANE") }

func ListPanes(ctx context.Context, format string) (string, error) {
	return process.Output(ctx, "tmux", "list-panes", "-a", "-F", format)
}
