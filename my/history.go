package main

import (
	"bufio"
	"fmt"
	"os"
	"path/filepath"
	"slices"
	"strings"
)

func commandHistory(name string, args []string) error {
	if !validFileAction(args) {
		return errUsage
	}
	file := os.Getenv("HISTFILE")
	if file == "" {
		return fmt.Errorf("my %s %s: HISTFILE is empty or unset", name, args[0])
	}
	if args[0] == "clean" {
		history, err := readHistory(file, true, true)
		if err != nil {
			return err
		}
		return cleanCommands(history.path, history.data, history.entries)
	}
	return manageHistory("ch", file, true, args[0], args[1:])
}

func directoryHistory(name string, args []string) error {
	if len(args) > 1 && args[0] == "list" && args[1] == "--repo" {
		return repositoryHistory(name, slices.Delete(args, 1, 2))
	}
	settings, err := loadSettings()
	if err != nil {
		return err
	}
	if len(args) > 0 && args[0] == "cd" {
		return visitDirectory(settings.DirectoryHistory, args[1:])
	}
	return pathHistory("dh", settings.DirectoryHistory, true, args)
}

func fileHistory(_ string, args []string) error {
	settings, err := loadSettings()
	if err != nil {
		return err
	}
	if len(args) > 0 && args[0] == "open" {
		return openRecentFile(settings.FileHistory, args[1:])
	}
	return pathHistory("fh", settings.FileHistory, false, args)
}

func pathHistory(kind, file string, directories bool, args []string) error {
	if !validFileAction(args) {
		return errUsage
	}
	if args[0] == "clean" {
		return cleanPaths(file, directories)
	}
	return manageHistory(kind, file, false, args[0], args[1:])
}

// Dispatch has checked the action itself.
func validFileAction(args []string) bool {
	return len(args) == 1 || (len(args) > 1 && args[0] != "edit" && args[0] != "clean")
}

// The actions that work the same for commands and paths.
func manageHistory(kind, file string, commands bool, action string, words []string) error {
	switch action {
	case "edit":
		return shellAction("edit", file)
	case "list":
		terms, deleting, err := listTerms(kind, words)
		if err != nil {
			return err
		}
		history, err := readHistory(file, commands, deleting)
		if err != nil {
			return err
		}
		selected, err := listHistory(history.keys(), terms, "")
		if err != nil || !deleting || len(selected) == 0 {
			return err
		}
		return history.delete(selected)
	case "copy":
		history, err := readHistory(file, commands, false)
		if err != nil {
			return err
		}
		selected, err := pick(history.keys(), action, words)
		if err != nil {
			return err
		}
		return shellAction("copy", selected[0])
	default:
		history, err := readHistory(file, commands, true)
		if err != nil {
			return err
		}
		selected, err := pick(history.keys(), action, words,
			"--multi", "--header", "Tab marks entries. Enter asks for confirmation.")
		if err != nil {
			return err
		}
		return history.delete(selected)
	}
}

// The cd alias and Alt-d open this picker on the whole screen.
func visitDirectory(file string, words []string) error {
	history, err := readHistory(file, false, false)
	if err != nil {
		return err
	}
	selected, err := pickPath(history.keys(), words, "--height", "100%")
	if err != nil {
		return err
	}
	return shellAction("cdls", selected)
}

func openRecentFile(file string, words []string) error {
	files, err := existingPaths(file, false)
	if err != nil {
		return err
	}
	selected, err := pickPath(files, words)
	if err != nil {
		return err
	}
	return shellAction("open_file", selected)
}

// Like the other pickers of the profile, show the current directory in the prompt.
func pickPath(paths, words []string, options ...string) (string, error) {
	if len(paths) == 0 {
		return "", errNoHistory
	}
	wd, _ := os.Getwd()
	args := []string{"--prompt", wd + " > ", "--query", strings.Join(words, " ")}
	selected, err := fzf(paths, "\n", append(args, options...)...)
	if err != nil {
		return "", err
	}
	return selected[0], nil
}

type historyFile struct {
	path     string
	data     []byte
	entries  []record
	commands bool
}

func readHistory(file string, commands, editing bool) (historyFile, error) {
	path, err := filepath.EvalSymlinks(file)
	if err != nil || !regularFile(path) {
		return historyFile{}, fmt.Errorf("No history file at %s", file)
	}
	data, err := os.ReadFile(path)
	if err != nil {
		return historyFile{}, err
	}
	entries, err := records(string(data), commands, editing)
	return historyFile{path, data, entries, commands}, err
}

// keys returns each distinct entry once, the newest first.
func (h historyFile) keys() []string {
	var keys []string
	for _, entry := range h.entries {
		keys = append(keys, entry.key)
	}
	// Bash appends commands. Path histories already put the newest visit first.
	if h.commands {
		slices.Reverse(keys)
	}
	return unique(keys)
}

func (h historyFile) delete(selected []string) error {
	remove := make(map[string]bool)
	for _, key := range selected {
		remove[key] = true
	}
	var kept strings.Builder
	count := 0
	for _, entry := range h.entries {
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
	if !h.commands {
		file, err := lockHistory(h.path)
		if err != nil {
			return err
		}
		defer file.Close()
	}
	return rewrite(h.path, h.data, kept.String())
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

func entryNoun(count int) string {
	if count == 1 {
		return "entry"
	}
	return "entries"
}
