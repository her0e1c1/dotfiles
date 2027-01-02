package ssh

import (
	"bufio"
	"context"
	"errors"
	"os/exec"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

func StartTunnel(ctx context.Context, host, address string) (*exec.Cmd, error) {
	ssh := process.SignalCommand(ctx, "ssh", "-nNT", "-S", "none",
		"-o", "ForkAfterAuthentication=no", "-o", "ClearAllForwardings=no",
		"-o", "ExitOnForwardFailure=yes", "-o", "PermitLocalCommand=yes",
		"-o", "LocalCommand=echo ready", "-D", address, "--", host)
	stdout, err := ssh.StdoutPipe()
	if err != nil {
		return nil, err
	}
	if err := ssh.Start(); err != nil {
		return nil, err
	}
	lines := bufio.NewScanner(stdout)
	for lines.Scan() {
		if lines.Text() == "ready" {
			return ssh, nil
		}
	}
	if err := ssh.Wait(); err != nil {
		return nil, err
	}
	return nil, errors.New("my proxy: SSH exited before the tunnel was ready")
}
