package main

import (
	"errors"
	"os/exec"
	"strings"

	"github.com/spf13/cobra"
)

func dockerCommand() *cobra.Command {
	return group(&cobra.Command{Use: "docker", Short: "Work with running Docker containers"},
		&cobra.Command{
			Use:   "shell",
			Short: "Pick a running container in fzf and start sh (detach with Ctrl-Q, Q)",
			Args:  cobra.NoArgs,
			RunE: func(cmd *cobra.Command, _ []string) error {
				ctx := cmd.Context()
				names, err := output(ctx, "docker", "ps", "--format", "{{.Names}}")
				if err != nil || names == "" {
					return err
				}
				selected, err := fzf(ctx, strings.Split(names, "\n"), "\n", "--prompt", "Docker > ")
				if exit, ok := errors.AsType[*exec.ExitError](err); ok &&
					(exit.ExitCode() == 1 || exit.ExitCode() == interruptExit) {
					return nil
				}
				if err != nil {
					return err
				}
				return run(ctx, "docker", "exec", "--detach-keys", "ctrl-q,q", "-it", selected[0], "sh")
			},
		},
	)
}
