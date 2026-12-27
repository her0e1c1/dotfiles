package main

import (
	"context"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"

	"github.com/spf13/cobra"
)

func hasCommand(name string) bool {
	_, err := exec.LookPath(name)
	return err == nil
}

func doctor(cmd *cobra.Command, _ []string) error {
	if _, err := fmt.Println("Current shell"); err != nil {
		return err
	}
	problems := shellProblems(cmd.Context())
	for _, problem := range problems {
		if _, err := fmt.Println("❌", problem); err != nil {
			return err
		}
	}
	if len(problems) == 0 {
		if _, err := fmt.Println("✅ Profile, fzf, clipboard command, Git identity and settings available"); err != nil {
			return err
		}
	}
	if err := checkInstallation(cmd.Context()); err != nil {
		return err
	}
	if len(problems) != 0 {
		return errFailed
	}
	return nil
}

func shellProblems(ctx context.Context) []string {
	var problems []string
	if os.Getenv("__PROFILE_LOADED") != "1" {
		problems = append(problems, "Shell profile stopped before the end")
	}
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
	if _, err := loadSettings(); err != nil {
		problems = append(problems, err.Error())
	}
	return problems
}

func checkInstallation(ctx context.Context) error {
	if _, err := fmt.Println("Dotfiles installation"); err != nil {
		return err
	}
	if !hasCommand("mise") {
		if _, err := fmt.Println("❌ mise is missing from PATH"); err != nil {
			return err
		}
		return errFailed
	}
	return run(ctx, "mise", "-C", filepath.Join(os.Getenv("HOME"), "dotfiles"), "run", "doctor")
}
