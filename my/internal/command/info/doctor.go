package info

import (
	"fmt"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
	"github.com/spf13/cobra"
)

func (o *options) doctor(*cobra.Command, []string) error {
	problems := missingTools()
	if o.json {
		if err := writeJSON(map[string][]string{"problems": problems}); err != nil {
			return err
		}
		if len(problems) > 0 {
			return process.ErrFailed
		}
		return nil
	}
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

type dependency struct{ name, users string }

func dependencies() []dependency {
	return []dependency{
		{"git", "my go, my history, my pr and my worktree"},
		{"fzf", "every picker"},
		{"rg", "my grep, my open --browser and my replace"},
		{"gh", "my pr, my worktree clean and my worktree purge --branches or --remote"},
		{"docker", "my docker and my traefik"},
		{"tmux", "my tmux"},
		{"lsof", "my port and my traefik"},
		{"curl", "my info ip and my traefik"},
		{"ssh", "my proxy"},
		{"perl", "my replace"},
		{"glow", "my open"},
		{"csvlens", "my open"},
	}
}

func missingTools() []string {
	problems := []string{}
	for _, tool := range dependencies() {
		if !process.HasCommand(tool.name) {
			problems = append(problems, tool.name+" is missing from PATH. Used by "+tool.users)
		}
	}
	if !process.HasCommand("pbcopy") && !process.HasCommand("clip.exe") {
		problems = append(problems, "pbcopy or clip.exe is missing from PATH. Used by my copy and every copy action")
	}
	return problems
}
