package system

import (
	"context"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

func Kill(ctx context.Context, signal, pid string) error {
	return process.Run(ctx, "kill", "-"+signal, pid)
}

func ShowProcess(ctx context.Context, pid string) error {
	return process.Run(ctx, "ps", "-ww", "-p", pid, "-o", "pid,ppid,command")
}

func Commands(ctx context.Context, joined string) map[string]string {
	commands := map[string]string{}
	processes, err := process.QuietOutput(ctx, "ps", "-ww", "-o", "pid=,command=", "-p", joined)
	if err != nil && processes == "" {
		return commands
	}
	for line := range strings.SplitSeq(processes, "\n") {
		pid, command, _ := strings.Cut(strings.TrimSpace(line), " ")
		commands[pid] = strings.Join(strings.Fields(command), " ")
	}
	return commands
}
