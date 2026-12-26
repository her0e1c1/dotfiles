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
		names := []string{"port", "pt", "ip", "env", "doctor", "go"}
		for name := range historyKinds {
			names = append(names, name)
		}
		slices.Sort(names)
		return names
	}
	name := before[0]
	kind := historyKinds[name]
	if len(before) == 1 {
		switch name {
		case "ip":
			return []string{"local", "global"}
		case "port", "pt":
			return []string{"list", "kill", "find", "open", "info", "cd", "pick"}
		}
		return historyActions(kind)
	}
	action := before[1]
	if (name == "port" || name == "pt") && action == "pick" && len(before) == 2 {
		return []string{"info", "open", "cd"}
	}
	if kind == "bh" && (action == "list" || action == "copy") && len(before) == 2 {
		return []string{"--all"}
	}
	if action != "list" || (kind != "ch" && kind != "dh" && kind != "fh") {
		return nil
	}
	query := before[2:]
	if kind == "dh" && len(query) == 0 {
		return []string{"--repo"}
	}
	if len(query) == 0 || query[0] == "--" || (kind == "dh" && query[0] == "--repo") || slices.Contains(query, "--delete") {
		return nil
	}
	// Bash keeps the quotes of an empty argument in COMP_WORDS.
	if strings.Trim(strings.Join(query, ""), " \t\n\r\"'") != "" {
		return []string{"--delete"}
	}
	return nil
}
