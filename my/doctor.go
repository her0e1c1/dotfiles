package main

import (
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
)

func hasCommand(name string) bool {
	_, err := exec.LookPath(name)
	return err == nil
}

func doctor(_ string, args []string) error {
	if len(args) != 0 {
		return errUsage
	}

	fmt.Println("Current shell")
	var result error
	fail := func(message string) {
		fmt.Println("❌", message)
		result = errFailed
	}
	if os.Getenv("__PROFILE_LOADED") != "1" {
		fail("Shell profile stopped before the end")
	}
	if !hasCommand("fzf") {
		fail("fzf is missing from PATH")
	}
	if !hasCommand("pbcopy") && !hasCommand("clip.exe") {
		fail("Clipboard unavailable: pbcopy or clip.exe required")
	}
	for _, key := range []string{"user.name", "user.email"} {
		if value, err := output("git", "config", "--global", "--includes", key); err != nil || value == "" {
			fail("Missing global Git " + key)
		}
	}
	if _, err := loadSettings(); err != nil {
		fail(err.Error())
	}
	if result == nil {
		fmt.Println("✅ Profile, fzf, clipboard command, Git identity and settings available")
	}

	fmt.Println("Dotfiles installation")
	if !hasCommand("mise") {
		fail("mise is missing from PATH")
		return errFailed
	}
	if err := run("mise", "-C", filepath.Join(os.Getenv("HOME"), "dotfiles"), "run", "doctor"); err != nil {
		return err
	}
	return result
}
