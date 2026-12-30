package history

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

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/lines"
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

func Directories() ([]string, error) {
	return ExistingDirectories(directoryPath())
}

func Files() ([]string, error) {
	return existingPaths(filePath(), false)
}

func ExistingDirectories(path string) ([]string, error) {
	return existingPaths(path, true)
}

func existingPaths(file string, directories bool) ([]string, error) {
	if !fsutil.RegularFile(file) {
		return nil, nil
	}
	data, err := os.ReadFile(file)
	if err != nil {
		return nil, err
	}
	return existing(lines.Unique(strings.Split(string(data), "\n")), directories), nil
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

func cleanPaths(path string, directories bool) error {
	if !fsutil.RegularFile(path) {
		return nil
	}
	path, err := filepath.EvalSymlinks(path)
	if err != nil {
		return err
	}
	return fsutil.WithLock(path, func() error {
		h, err := readHistory(path, false, false)
		if err != nil {
			return err
		}
		var kept strings.Builder
		for _, entry := range h.keys() {
			matches, err := matchesPath(entry, directories)
			if err != nil {
				return err
			}
			if matches {
				kept.WriteString(entry + "\n")
			}
		}
		return fsutil.ReplaceFile(path, kept.String(), h.data, 0o600)
	})
}

func directoryPath() string {
	return fsutil.InHome(".config/my/dirs")
}

func filePath() string {
	return fsutil.InHome(".config/my/files")
}

func RecordVisit(path string) error {
	if fsutil.RegularFile(path) {
		return RecordPath(filePath(), path)
	}
	return RecordPath(directoryPath(), path)
}

func RecordPath(path, value string) error {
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
	return fsutil.WithLock(path, func() error {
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
		return fsutil.ReplaceFile(path, updated.String(), nil, 0o600)
	})
}

func ForgetPaths(path string, paths []string) error {
	if len(paths) == 0 || !fsutil.RegularFile(path) {
		return nil
	}
	return fsutil.WithLock(path, func() error {
		h, err := readHistory(path, false, false)
		if err != nil {
			return err
		}
		kept, _ := h.without(paths)
		return fsutil.ReplaceFile(h.path, kept, h.data, 0o600)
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
		err = fsutil.ReplaceFile(path, kept+string(current[len(original):]), current, 0o600)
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
