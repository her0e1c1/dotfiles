package history

import (
	"errors"
	"fmt"
	"os"
	"regexp"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/filesystem"
	"github.com/her0e1c1/dotfiles/my/internal/core/lines"
)

type BashHistory struct{}

func Commands() ([]string, error) {
	return BashHistory{}.Entries()
}

func (BashHistory) Path() (string, error) {
	if path := os.Getenv("HISTFILE"); path != "" {
		return path, nil
	}
	return "", errors.New("HISTFILE is empty or unset")
}

func (b BashHistory) Entries() ([]string, error) {
	h, err := b.read(false)
	if err != nil {
		return nil, err
	}
	return b.entries(h), nil
}

func (b BashHistory) Remove(values Selection, confirm func(int) (bool, error)) error {
	h, err := b.read(true)
	if err != nil {
		return err
	}
	return h.remove(b.entries(h), values, confirm)
}

func (b BashHistory) Clean() error {
	return b.clean(false)
}

func (b BashHistory) CleanStartup() error {
	return b.clean(true)
}

func (b BashHistory) Clear() (Clearing, error) {
	path, err := b.Path()
	if err != nil {
		return Clearing{Path: "", Count: 0, Apply: nil}, err
	}
	return clearing(path, true)
}

func (b BashHistory) read(editing bool) (historyFile, error) {
	path, err := b.Path()
	if err != nil {
		return historyFile{}, err
	}
	return readHistory(path, true, editing)
}

func (BashHistory) entries(h historyFile) []string {
	keys := h.keys()
	slices.Reverse(keys)
	return lines.Unique(keys)
}

func (b BashHistory) clean(startup bool) error {
	path, err := b.Path()
	if err != nil {
		return err
	}
	return cleanCommandFile(path, startup)
}

func LiveCommands(data string) []string {
	number := regexp.MustCompile(`(?m)^[ \t]*\d+[ *][ \t]*`)
	commands := strings.Split(number.ReplaceAllString(data, ""), "\n")
	slices.Reverse(commands)
	return lines.Unique(commands)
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
				return nil, errors.New("Mixed history timestamp formats. Use my history command edit to remove lines.")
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

const StartupDuplicateLimit = 1000

type commandCleanup struct {
	kept        []string
	trimmed     int
	reformatted bool
}

func cleanCommandFile(path string, startup bool) error {
	file, err := readHistory(path, true, !startup)
	if err != nil {
		return err
	}
	return filesystem.WithLock(file.path, func() error {
		if file, err = readHistory(file.path, true, !startup); err != nil {
			return err
		}
		return cleanCommands(file.path, file.data, file.entries, startup)
	})
}

func cleanCommands(path string, original []byte, entries []record, startup bool) error {
	cleanup := dedupeCommands(entries, startup)
	count := len(entries) - len(cleanup.kept)
	if startup && !cleanup.reformatted && count < StartupDuplicateLimit {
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
