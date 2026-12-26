package main

import (
	"bufio"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"slices"
	"strings"
)

var historyKinds = map[string]string{
	"ch": "ch", "command_history": "ch",
	"dh": "dh", "directory_history": "dh",
	"fh": "fh", "file_history": "fh",
	"rh": "rh", "repository_history": "rh",
	"bh": "bh", "branch_history": "bh",
}

func historyActions(kind string) []string {
	switch kind {
	case "bh":
		return []string{"list", "copy", "switch"}
	case "rh":
		return []string{"list", "cd", "copy"}
	case "fh":
		return []string{"edit", "list", "copy", "delete", "clean", "open"}
	case "ch", "dh":
		return []string{"edit", "list", "copy", "delete", "clean"}
	}
	return nil
}

func history(name string, args []string) error {
	kind := historyKinds[name]
	if len(args) == 0 && (kind == "bh" || kind == "rh") {
		args = []string{"list"}
	}
	if len(args) == 0 || !slices.Contains(historyActions(kind), args[0]) {
		return usage(help)
	}
	action, words := args[0], args[1:]
	if (action == "edit" || action == "clean") && len(words) > 0 {
		return usage(help)
	}
	if kind == "bh" {
		return branchHistory(action, words)
	}
	if kind == "dh" && action == "list" && len(words) > 0 && words[0] == "--repo" {
		kind, words = "rh", words[1:]
	}
	file := os.Getenv("MYDIRS_HISTORY")
	switch kind {
	case "ch":
		file = os.Getenv("HISTFILE")
		if file == "" {
			return fmt.Errorf("my %s %s: HISTFILE is empty or unset", name, action)
		}
	case "fh":
		file = os.Getenv("RECENT_FILES")
	}
	if action == "edit" {
		return shellAction("edit", file)
	}
	if action == "open" {
		files, err := existingPaths(file, false)
		if err != nil {
			return err
		}
		selected, err := pick(files, action, words)
		if err != nil {
			return err
		}
		return shellAction("open_file", selected[0])
	}
	if action == "clean" && kind != "ch" {
		return cleanPaths(file, kind == "dh")
	}
	return fileHistory(file, kind, action, words)
}

func fileHistory(file, kind, action string, words []string) error {
	var deleting bool
	if action == "list" {
		var err error
		words, deleting, err = listTerms(kind, words)
		if err != nil {
			return err
		}
	}

	path, err := filepath.EvalSymlinks(file)
	if err != nil || !regularFile(path) {
		return fmt.Errorf("No history file at %s", file)
	}
	data, err := os.ReadFile(path)
	if err != nil {
		return err
	}
	entries, err := records(string(data), kind == "ch", action == "clean" || action == "delete" || deleting)
	if err != nil {
		return err
	}
	if action == "clean" {
		return cleanCommands(path, data, entries)
	}

	var commands []string
	for _, entry := range entries {
		commands = append(commands, entry.key)
	}
	// Bash appends commands. Path histories already put the newest visit first.
	if kind == "ch" {
		slices.Reverse(commands)
	}
	commands = unique(commands)
	if kind == "rh" {
		commands = repositoryRoots(commands)
	}
	if action == "list" {
		selected, err := listHistory(commands, words, "")
		if err != nil || !deleting || len(selected) == 0 {
			return err
		}
		return deleteEntries(path, data, entries, selected, kind != "ch")
	}
	selected, err := pick(commands, action, words)
	if err != nil {
		return err
	}
	switch action {
	case "cd":
		return shellAction("cdls", selected[0])
	case "copy":
		return shellAction("copy", selected[0])
	case "delete":
		return deleteEntries(path, data, entries, selected, kind != "ch")
	}
	return usage(help)
}

func unique(values []string) []string {
	seen := make(map[string]bool)
	var result []string
	for _, v := range values {
		if v != "" && !seen[v] {
			seen[v] = true
			result = append(result, v)
		}
	}
	return result
}

func pick(commands []string, action string, words []string) ([]string, error) {
	if len(commands) == 0 {
		return nil, errors.New("History is empty.")
	}
	// Keep multiline commands together in both directions.
	separator := "\x00"
	args := []string{"--scheme=history", "--read0", "--print0", "--prompt", action + " > "}
	if action == "open" {
		// Match the recent-file picker in the editor shortcut.
		separator = "\n"
		wd, _ := os.Getwd()
		args = []string{"--prompt", wd + " > "}
	}
	args = append(args, "--query", strings.Join(words, " "))
	if action == "delete" {
		args = append(args, "--multi", "--header", "Tab marks entries. Enter asks for confirmation.")
	}
	picker := exec.Command("fzf", args...)
	input := strings.Join(commands, separator)
	if action == "open" {
		input += "\n"
	}
	picker.Stdin = strings.NewReader(input)
	picker.Stderr = os.Stderr
	out, err := picker.Output()
	if err != nil {
		return nil, err
	}
	if len(out) == 0 {
		return nil, errFailed
	}
	selected := strings.Split(strings.TrimSuffix(string(out), separator), separator)
	valid := make(map[string]bool, len(commands))
	for _, command := range commands {
		valid[command] = true
	}
	for _, item := range selected {
		if !valid[item] {
			return nil, errors.New("Unexpected selection from fzf.")
		}
	}
	return selected, nil
}

func entryNoun(count int) string {
	if count == 1 {
		return "entry"
	}
	return "entries"
}

func deleteEntries(path string, original []byte, entries []record, selected []string, lock bool) error {
	remove := make(map[string]bool)
	for _, key := range selected {
		remove[key] = true
	}
	var kept strings.Builder
	count := 0
	for _, entry := range entries {
		if remove[entry.key] {
			count++
		} else {
			kept.WriteString(entry.raw)
		}
	}
	if _, err := fmt.Fprintf(os.Stderr, "Delete %d matching history %s? [y/N] ", count, entryNoun(count)); err != nil {
		return err
	}
	answer, _ := bufio.NewReader(os.Stdin).ReadString('\n')
	if !strings.EqualFold(strings.TrimSpace(answer), "y") {
		return nil
	}
	// Other shells prepend paths. Never hold their lock while waiting for input.
	if lock {
		file, err := lockHistory(path)
		if err != nil {
			return err
		}
		defer file.Close()
	}
	return rewrite(path, original, kept.String())
}
