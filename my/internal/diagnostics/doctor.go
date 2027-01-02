package diagnostics

import (
	"fmt"

	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

func doctor(*cobra.Command, []string) error {
	problems := missingTools()
	if len(problems) == 0 {
		_, err := fmt.Println("✅ Every tool that my uses is available")
		return err
	}
	for _, problem := range problems {
		if _, err := fmt.Println("❌", problem); err != nil {
			return err
		}
	}
	return process.ErrFailed
}

func missingTools() []string {
	var problems []string
	for _, tool := range []struct{ name, users string }{
		{"git", "my branch, my go, my history and my worktree"},
		{"fzf", "every picker"},
		{"rg", "my grep, my md and my replace"},
		{"gh", "my branch purge, my worktree clean and my worktree go --pr"},
		{"docker", "my docker and my traefik"},
		{"tmux", "my tmux"},
		{"lsof", "my port and my traefik"},
		{"curl", "my ip and my traefik"},
		{"ssh", "my proxy"},
		{"perl", "my replace"},
		{"glow", "my md"},
		{"csvlens", "my csv"},
	} {
		if !process.HasCommand(tool.name) {
			problems = append(problems, tool.name+" is missing from PATH. Used by "+tool.users)
		}
	}
	if !process.HasCommand("pbcopy") && !process.HasCommand("clip.exe") {
		problems = append(problems, "pbcopy or clip.exe is missing from PATH. Used by my copy and every copy action")
	}
	return problems
}
