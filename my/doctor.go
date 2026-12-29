package main

import (
	"context"
	"fmt"
	"os/exec"

	"github.com/spf13/cobra"
)

func hasCommand(name string) bool {
	_, err := exec.LookPath(name)
	return err == nil
}

func doctor(cmd *cobra.Command, _ []string) error {
	problems := shellProblems(cmd.Context())
	if len(problems) == 0 {
		_, err := fmt.Println("✅ fzf, clipboard command and global Git identity available")
		return err
	}
	for _, problem := range problems {
		if _, err := fmt.Println("❌", problem); err != nil {
			return err
		}
	}
	return errFailed
}

func shellProblems(ctx context.Context) []string {
	var problems []string
	if !hasCommand("fzf") {
		problems = append(problems, "fzf is missing from PATH")
	}
	if !hasCommand("pbcopy") && !hasCommand("clip.exe") {
		problems = append(problems, "Clipboard unavailable: pbcopy or clip.exe required")
	}
	for _, key := range []string{"user.name", "user.email"} {
		if value, err := output(ctx, "git", "config", "--global", "--includes", key); err != nil || value == "" {
			problems = append(problems, "Missing global Git "+key)
		}
	}
	return problems
}
