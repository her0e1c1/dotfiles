package main

import (
	"bytes"
	"errors"
	"fmt"
	"io"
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

var timestamp = regexp.MustCompile(`(?m)^#\d+\n`)

func records(data string, commands, editing bool) ([]record, error) {
	var dates [][]int
	plain := data
	if commands {
		dates = timestamp.FindAllStringIndex(data, -1)
		if len(dates) > 0 {
			plain = data[:dates[0][0]]
			if editing && plain != "" {
				return nil, errors.New("Mixed history timestamp formats. Use my hc edit to remove lines.")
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

const unknownTime = "#0\n"

func (r record) timestamped() string {
	if strings.TrimSuffix(r.raw, "\n") == r.key {
		return unknownTime + r.key + "\n"
	}
	if !strings.HasSuffix(r.raw, "\n") {
		return r.raw + "\n"
	}
	return r.raw
}

const startupDuplicateLimit = 1000

type commandCleanup struct {
	kept        []string
	trimmed     int
	reformatted bool
}

func cleanCommands(path string, original []byte, entries []record, startup bool) error {
	cleanup := dedupeCommands(entries, startup)
	count := len(entries) - len(cleanup.kept)
	if startup && !cleanup.reformatted && count < startupDuplicateLimit {
		return printCleanup(0, 0)
	}
	if cleanup.reformatted || count > 0 || cleanup.trimmed > 0 {
		if err := rewrite(path, original, strings.Join(cleanup.kept, "")); err != nil {
			return err
		}
	}
	return printCleanup(count, cleanup.trimmed)
}

func dedupeCommands(entries []record, startup bool) commandCleanup {
	var cleanup commandCleanup
	seen := make(map[string]bool)
	for _, entry := range slices.Backward(entries) {
		raw := entry.raw
		if startup {
			raw = entry.timestamped()
			cleanup.reformatted = cleanup.reformatted || raw != entry.raw
		}
		if strings.HasPrefix(raw, unknownTime) {
			cleanup.kept = append(cleanup.kept, raw)
			continue
		}
		key := trimCommand(entry.key)
		if key != "" && seen[key] {
			continue
		}
		seen[key] = true
		if key != entry.key {
			body := strings.TrimSuffix(raw, "\n")
			raw = strings.TrimSuffix(body, entry.key) + key + raw[len(body):]
			cleanup.trimmed++
		}
		cleanup.kept = append(cleanup.kept, raw)
	}
	slices.Reverse(cleanup.kept)
	return cleanup
}

func printCleanup(removed, trimmed int) error {
	_, err := fmt.Printf("Removed %d duplicate history %s.\n", removed, entryNoun(removed))
	if err != nil || trimmed == 0 {
		return err
	}
	noun := "commands"
	if trimmed == 1 {
		noun = "command"
	}
	_, err = fmt.Printf("Trimmed trailing whitespace from %d %s.\n", trimmed, noun)
	return err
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
		matches, err := matchesPath(path, directories)
		return err != nil || !matches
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

func withHistoryLock(path string, edit func() error) error {
	lock, err := os.OpenFile(path+".lock", os.O_CREATE|os.O_WRONLY, 0o600)
	if err != nil {
		return err
	}
	for {
		err = unix.Flock(int(lock.Fd()), unix.LOCK_EX)
		if !errors.Is(err, unix.EINTR) {
			break
		}
	}
	if err == nil {
		err = edit()
	}
	return errors.Join(err, lock.Close())
}

func cleanPaths(path string, directories bool) error {
	if !regularFile(path) {
		return nil
	}
	path, err := filepath.EvalSymlinks(path)
	if err != nil {
		return err
	}
	return withHistoryLock(path, func() error {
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
		return replaceFile(path, kept.String(), history.data, 0o600)
	})
}

func inHome(path string) string {
	return filepath.Join(os.Getenv("HOME"), path)
}

func directoryHistoryPath() string {
	return inHome(".config/my/dirs")
}

func fileHistoryPath() string {
	return inHome(".config/my/files")
}

func recordVisit(path string) error {
	if regularFile(path) {
		return recordPath(fileHistoryPath(), path)
	}
	return recordPath(directoryHistoryPath(), path)
}

func recordPath(path, value string) error {
	value, err := filepath.Abs(value)
	if err != nil {
		return err
	}
	if err := os.MkdirAll(filepath.Dir(path), 0o700); err != nil {
		return err
	}
	if resolved, err := filepath.EvalSymlinks(path); err == nil {
		path = resolved
	}
	return withHistoryLock(path, func() error {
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
		return replaceFile(path, updated.String(), nil, 0o600)
	})
}

func rewrite(path string, original []byte, kept string) error {
	replaced, err := os.Open(filepath.Clean(path))
	if err != nil {
		return err
	}
	current, err := io.ReadAll(replaced)
	if err == nil && !bytes.HasPrefix(current, original) {
		err = errChanged
	}
	if err == nil {
		err = replaceFile(path, kept+string(current[len(original):]), current, 0o600)
	}
	if err == nil {
		err = appendLateWrites(path, replaced)
	}
	return errors.Join(err, replaced.Close())
}

func appendLateWrites(path string, replaced *os.File) error {
	late, err := io.ReadAll(replaced)
	if err != nil || len(late) == 0 {
		return err
	}
	file, err := os.OpenFile(filepath.Clean(path), os.O_WRONLY|os.O_APPEND, 0)
	if err != nil {
		return err
	}
	_, err = file.Write(late)
	return errors.Join(err, file.Close())
}

var errChanged = errors.New("History changed. Run the command again.")

func replaceFile(path, updated string, expected []byte, mode os.FileMode) error {
	tmp, err := os.CreateTemp(filepath.Dir(path), ".my-*")
	if err != nil {
		return err
	}
	_, err = tmp.WriteString(updated)
	if err == nil && mode != 0o600 {
		err = tmp.Chmod(mode)
	}
	err = errors.Join(err, tmp.Close())
	if err == nil && expected != nil {
		err = checkContents(path, expected)
	}
	if err == nil {
		err = os.Rename(tmp.Name(), path)
	}
	if err != nil {
		return errors.Join(err, os.Remove(tmp.Name()))
	}
	return nil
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
