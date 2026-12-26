package main

import (
	"bytes"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"regexp"
	"slices"
	"strings"

	"golang.org/x/sys/unix"
)

// Keep raw bytes (including timestamps and line endings) for untouched records.
type record struct {
	key, raw string
}

var timestamp = regexp.MustCompile(`(?m)^#[0-9]+\n`)

func records(data string, commands, editing bool) ([]record, error) {
	var dates [][]int
	plain := data
	if commands {
		dates = timestamp.FindAllStringIndex(data, -1)
		if len(dates) > 0 {
			plain = data[:dates[0][0]]
			if editing && plain != "" {
				return nil, errors.New("Mixed history timestamp formats. Use my ch edit to remove lines.")
			}
		}
	}
	var entries []record
	for line := range strings.SplitAfterSeq(plain, "\n") {
		if line != "" {
			entries = append(entries, record{strings.TrimSuffix(line, "\n"), line})
		}
	}
	// A timestamp starts a Bash command that may span several lines.
	for i, date := range dates {
		end := len(data)
		if i+1 < len(dates) {
			end = dates[i+1][0]
		}
		entries = append(entries, record{strings.TrimSuffix(data[date[1]:end], "\n"), data[date[0]:end]})
	}
	return entries, nil
}

func trimCommand(command string) string {
	trimmed := strings.TrimRight(command, " \t")
	// An odd number of backslashes quotes the first space or tab as data.
	if len(trimmed) < len(command) && (len(trimmed)-len(strings.TrimRight(trimmed, "\\")))%2 == 1 {
		return command[:len(trimmed)+1]
	}
	return trimmed
}

func cleanCommands(path string, original []byte, entries []record) error {
	seen := make(map[string]bool)
	var kept []string
	trimmed := 0
	// Keep the most recent timestamp and position of each command.
	for _, entry := range slices.Backward(entries) {
		key := trimCommand(entry.key)
		if key != "" && seen[key] {
			continue
		}
		seen[key] = true
		raw := entry.raw
		if key != entry.key {
			body := strings.TrimSuffix(raw, "\n")
			raw = strings.TrimSuffix(body, entry.key) + key + raw[len(body):]
			trimmed++
		}
		kept = append(kept, raw)
	}
	count := len(entries) - len(kept)
	if count > 0 || trimmed > 0 {
		slices.Reverse(kept)
		if err := rewrite(path, original, strings.Join(kept, "")); err != nil {
			return err
		}
	}
	fmt.Printf("Removed %d duplicate history %s.\n", count, entryNoun(count))
	if trimmed > 0 {
		noun := "commands"
		if trimmed == 1 {
			noun = "command"
		}
		fmt.Printf("Trimmed trailing whitespace from %d %s.\n", trimmed, noun)
	}
	return nil
}

func regularFile(path string) bool {
	info, err := os.Stat(path)
	return err == nil && info.Mode().IsRegular()
}

func existingPaths(file string, directories bool) ([]string, error) {
	if !regularFile(file) {
		return nil, nil
	}
	data, err := os.ReadFile(file)
	if err != nil {
		return nil, err
	}
	paths := unique(strings.Split(string(data), "\n"))
	paths = slices.DeleteFunc(paths, func(path string) bool {
		info, err := os.Stat(path)
		if err != nil {
			return true
		}
		if directories {
			return !info.IsDir()
		}
		return !info.Mode().IsRegular()
	})
	return paths, nil
}

func lockHistory(path string) (*os.File, error) {
	lock, err := os.OpenFile(path+".lock", os.O_CREATE|os.O_WRONLY, 0600)
	if err != nil {
		return nil, err
	}
	// A signal can interrupt the wait for another pane. Retry, as Go's own file lock does.
	for {
		err = unix.Flock(int(lock.Fd()), unix.LOCK_EX)
		if err != unix.EINTR {
			break
		}
	}
	if err != nil {
		lock.Close()
		return nil, err
	}
	return lock, nil
}

func cleanPaths(path string, directories bool) error {
	if !regularFile(path) {
		return nil
	}
	path, err := filepath.EvalSymlinks(path)
	if err != nil {
		return err
	}
	lock, err := lockHistory(path)
	if err != nil {
		return err
	}
	defer lock.Close()
	paths, err := existingPaths(path, directories)
	if err != nil {
		return err
	}
	kept := ""
	if len(paths) > 0 {
		kept = strings.Join(paths, "\n") + "\n"
	}
	return replaceFile(path, kept, nil)
}

// The prompt records its directory, and open_file the file that it opens.
func recordVisit(path string) error {
	settings, err := loadSettings()
	if err != nil {
		return err
	}
	if regularFile(path) {
		return recordPath(settings.FileHistory, path)
	}
	return recordPath(settings.DirectoryHistory, path)
}

// A visit moves to the front under the same lock used by clean and delete.
// An interrupted update must leave the old list intact.
func recordPath(path, value string) error {
	value, err := filepath.Abs(value)
	if err != nil {
		return err
	}
	if resolved, err := filepath.EvalSymlinks(path); err == nil {
		path = resolved
	}
	lock, err := lockHistory(path)
	if err != nil {
		return err
	}
	defer lock.Close()
	data, err := os.ReadFile(path)
	if err != nil && !os.IsNotExist(err) {
		return err
	}
	var updated strings.Builder
	updated.WriteString(value + "\n")
	for line := range strings.SplitAfterSeq(string(data), "\n") {
		if strings.TrimSuffix(line, "\n") != value {
			updated.WriteString(line)
		}
	}
	return replaceFile(path, updated.String(), nil)
}

// Keep appends from other panes, but refuse to overwrite conflicting edits.
func rewrite(path string, original []byte, kept string) error {
	current, err := os.ReadFile(path)
	if err != nil {
		return err
	}
	if !bytes.HasPrefix(current, original) {
		return errChanged
	}
	return replaceFile(path, kept+string(current[len(original):]), current)
}

var errChanged = errors.New("History changed. Run the command again.")

func replaceFile(path, updated string, expected []byte) error {
	tmp, err := os.CreateTemp(filepath.Dir(path), ".my-history-*")
	if err != nil {
		return err
	}
	defer os.Remove(tmp.Name())
	_, err = tmp.WriteString(updated)
	closeErr := tmp.Close()
	if err != nil {
		return err
	}
	if closeErr != nil {
		return closeErr
	}
	if expected != nil {
		current, err := os.ReadFile(path)
		if err != nil {
			return err
		}
		if !bytes.Equal(current, expected) {
			return errChanged
		}
	}
	return os.Rename(tmp.Name(), path)
}
