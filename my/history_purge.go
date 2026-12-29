package main

import (
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"slices"

	"github.com/spf13/cobra"
)

func historyPurgeCommand(kinds ...history) *cobra.Command {
	scope := "command, directory and file histories"
	if len(kinds) == 1 {
		scope = string(kinds[0]) + " history"
	}
	short := "Clear the " + scope + " after confirmation"
	long := short + ".\nShow saved entry counts and paths without printing the entries."
	if slices.Contains(kinds, bashCommands) {
		long += `
Clear HISTFILE and, with my init bash, the calling shell's history.
Other shells keep their in-memory history.`
	}
	if slices.Contains(kinds, visitedDirectories) {
		long += `
This also clears the visits used by my hr. The prompt hook records
the current directory again at the next prompt.`
	}
	if slices.Contains(kinds, visitedDirectories) || slices.Contains(kinds, openedFiles) {
		long += "\nKeep the files, directories and Git reflogs intact."
	}
	return &cobra.Command{
		Use:   purgeAction,
		Short: short,
		Long:  long,
		Args:  cobra.NoArgs,
		RunE: func(*cobra.Command, []string) error {
			return purgeHistories(kinds)
		},
	}
}

func historyPurgeTargets(kinds []history) ([]historyFile, string, error) {
	var files []historyFile
	var preview []byte
	for _, kind := range kinds {
		path, err := kind.path()
		if err != nil {
			return nil, "", err
		}
		if kind != bashCommands && !filepath.IsAbs(path) {
			return nil, "", errors.New("HOME must be an absolute path to purge path histories")
		}
		if _, statErr := os.Stat(path); os.IsNotExist(statErr) {
			continue
		}
		file, err := readHistory(path, kind == bashCommands, false)
		if err != nil {
			return nil, "", err
		}
		if len(file.data) == 0 {
			continue
		}
		count := len(file.entries)
		preview = fmt.Appendf(preview, "%s  %d %s  %q\n", kind, count, entryNoun(count), file.path)
		files = append(files, file)
	}
	return files, string(preview), nil
}

func purgeHistories(kinds []history) error {
	files, preview, err := historyPurgeTargets(kinds)
	if err != nil {
		return err
	}
	clearShell := shell != nil && slices.Contains(kinds, bashCommands)
	if clearShell {
		preview += "This will also clear the calling Bash shell's history.\n"
	}
	if preview == "" {
		_, err = fmt.Println("No history to purge.")
		return err
	}
	ok, err := confirm(preview + "Clear this history? [y/N] ")
	if err != nil || !ok {
		return err
	}
	for _, file := range files {
		if err := file.rewrite(""); err != nil {
			return fmt.Errorf("clear %q: %w", file.path, err)
		}
	}
	if clearShell {
		return runInShell("builtin history -c")
	}
	return nil
}
