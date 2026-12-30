package diagnostics

import (
	"context"
	"fmt"

	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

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
	return process.ErrFailed
}

func shellProblems(ctx context.Context) []string {
	var problems []string
	if !process.HasCommand("fzf") {
		problems = append(problems, "fzf is missing from PATH")
	}
	if !process.HasCommand("pbcopy") && !process.HasCommand("clip.exe") {
		problems = append(problems, "Clipboard unavailable: pbcopy or clip.exe required")
	}
	for _, key := range []string{"user.name", "user.email"} {
		if value, err := process.Output(ctx, "git", "config", "--global", "--includes", key); err != nil || value == "" {
			problems = append(problems, "Missing global Git "+key)
		}
	}
	return problems
}
