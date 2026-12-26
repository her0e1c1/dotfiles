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
	if len(trimmed) < len(command) && (len(trimmed)-len(strings.TrimRight(trimmed, "\\")))%2 == 1 {
		return command[:len(trimmed)+1]
	}
	return trimmed
}

func cleanCommands(path string, original []byte, entries []record) error {
	seen := make(map[string]bool)
	var kept []string
	trimmed := 0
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
	return existing(unique(strings.Split(string(data), "\n")), directories), nil
}

func matchesPath(path string, directories bool) (bool, error) {
	info, err := os.Stat(path)
	if os.IsNotExist(err) {
		return false, nil
	}
	if err != nil {
		return false, err
	}
	if directories {
		return info.IsDir(), nil
	}
	return info.Mode().IsRegular(), nil
}

func existing(paths []string, directories bool) []string {
	return slices.DeleteFunc(paths, func(path string) bool {
		matches, _ := matchesPath(path, directories)
		return !matches
	})
}

func withoutCurrent(directories []string) []string {
	current, err := os.Stat(".")
	if err != nil {
		return directories
	}
	var others []string
	for _, path := range directories {
		if info, err := os.Stat(path); err != nil || !os.SameFile(info, current) {
			others = append(others, path)
		}
	}
	return others
}

func lockHistory(path string) (*os.File, error) {
	lock, err := os.OpenFile(path+".lock", os.O_CREATE|os.O_WRONLY, 0600)
	if err != nil {
		return nil, err
	}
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
	history, err := readHistory(path, false, false)
	if err != nil {
		return err
	}
	var kept strings.Builder
	for _, entry := range history.keys() {
		matches, err := matchesPath(entry, directories)
		if err != nil {
			return err
		}
		if matches {
			kept.WriteString(entry + "\n")
		}
	}
	return replaceFile(path, kept.String(), history.data, 0600)
}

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
	return replaceFile(path, updated.String(), nil, 0600)
}

func rewrite(path string, original []byte, kept string) error {
	current, err := os.ReadFile(path)
	if err != nil {
		return err
	}
	if !bytes.HasPrefix(current, original) {
		return errChanged
	}
	return replaceFile(path, kept+string(current[len(original):]), current, 0600)
}

var errChanged = errors.New("History changed. Run the command again.")

func replaceFile(path, updated string, expected []byte, mode os.FileMode) error {
	tmp, err := os.CreateTemp(filepath.Dir(path), ".my-*")
	if err != nil {
		return err
	}
	defer os.Remove(tmp.Name())
	_, err = tmp.WriteString(updated)
	if err == nil && mode != 0600 {
		err = tmp.Chmod(mode)
	}
	closeErr := tmp.Close()
	if err != nil {
		return err
	}
	if closeErr != nil {
		return closeErr
	}
	if expected != nil {
		if err := checkContents(path, expected); err != nil {
			return err
		}
	}
	return os.Rename(tmp.Name(), path)
}

func checkContents(path string, expected []byte) error {
	current, err := os.ReadFile(path)
	if err != nil {
		return err
	}
	if !bytes.Equal(current, expected) {
		return fmt.Errorf("%s changed since it was read", path)
	}
	return nil
}
