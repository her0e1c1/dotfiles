package main

import (
	"fmt"
	"slices"
	"strings"
)

// Bash supplies the words up to and including the one under the cursor.
func complete(words []string) {
	if len(words) == 0 {
		return
	}
	for _, choice := range choices(words[:len(words)-1]) {
		if strings.HasPrefix(choice, words[len(words)-1]) {
			fmt.Println(choice)
		}
	}
}

func choices(before []string) []string {
	if len(before) == 0 {
		var names []string
		for _, c := range commands {
			names = append(names, c.names...)
		}
		slices.Sort(names)
		return names
	}
	c, _ := findCommand(before[0])
	if c.actions == nil && c.choices != nil {
		return c.choices("", before[1:])
	}
	if len(before) == 1 {
		return c.actions
	}
	if c.choices == nil {
		return nil
	}
	return c.choices(before[1], before[2:])
}

func replaceChoices(_ string, words []string) []string {
	options := []string{"-y", "--yes", "--dry-run", "-h", "--help"}
	for _, word := range words {
		switch word {
		case "--", "-h", "--help":
			return nil
		case "-y", "--yes", "--dry-run":
			options = []string{"-h", "--help"}
		}
	}
	return options
}

func deletionChoices(action string, words []string) []string {
	if action != "list" || len(words) == 0 || words[0] == "--" || slices.Contains(words, "--delete") {
		return nil
	}
	// Bash keeps the quotes of an empty argument in COMP_WORDS.
	if strings.Trim(strings.Join(words, ""), " \t\n\r\"'") == "" {
		return nil
	}
	return []string{"--delete"}
}

func directoryChoices(action string, words []string) []string {
	if action == "list" && len(words) == 0 {
		return []string{"--repo"}
	}
	// Repository lists are read-only.
	if len(words) > 0 && words[0] == "--repo" {
		return nil
	}
	return deletionChoices(action, words)
}

func branchChoices(action string, words []string) []string {
	if (action == "list" || action == "copy") && len(words) == 0 {
		return []string{"--all"}
	}
	return nil
}

func portChoices(action string, words []string) []string {
	if action == "pick" && len(words) == 0 {
		return []string{"info", "open", "cd"}
	}
	return nil
}
