package history

import (
	"bytes"
	"errors"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
)

type History interface {
	Path() (string, error)
	Entries() ([]string, error)
	Remove(values Selection, confirm func(count int) (bool, error)) error
	Clean() error
	Clear() (Clearing, error)
}

type Selection func(entries []string) ([]string, error)

type Clearing struct {
	Path  string
	Count int
	Apply func() error
}

func clearing(path string, commands bool) (Clearing, error) {
	none := Clearing{Path: "", Count: 0, Apply: nil}
	if _, err := os.Stat(path); os.IsNotExist(err) {
		return none, nil
	}
	file, err := readHistory(path, commands, false)
	if err != nil || len(file.data) == 0 {
		return none, err
	}
	return Clearing{Path: file.path, Count: len(file.entries), Apply: func() error { return file.rewrite("") }}, nil
}

type record struct {
	key, raw string
}

type historyFile struct {
	path    string
	data    []byte
	entries []record
}

func readHistory(file string, commands, editing bool) (historyFile, error) {
	path, err := filepath.EvalSymlinks(file)
	if err != nil || !fsutil.RegularFile(path) {
		return historyFile{}, fmt.Errorf("No history file at %s", file)
	}
	data, err := os.ReadFile(path)
	if err != nil {
		return historyFile{}, err
	}
	entries, err := records(string(data), commands, editing)
	return historyFile{path, data, entries}, err
}

func (h historyFile) keys() []string {
	keys := make([]string, len(h.entries))
	for i, entry := range h.entries {
		keys[i] = entry.key
	}
	return keys
}

func (h historyFile) without(selected []string) (string, int) {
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
	return kept.String(), count
}

func (h historyFile) remove(entries []string, values Selection, confirm func(int) (bool, error)) error {
	selected, err := values(entries)
	if err != nil || len(selected) == 0 {
		return err
	}
	kept, count := h.without(selected)
	confirmed, err := confirm(count)
	if err != nil || !confirmed {
		return err
	}
	return h.rewrite(kept)
}

func (h historyFile) rewrite(kept string) error {
	return fsutil.WithLock(h.path, func() error { return rewrite(h.path, h.data, kept) })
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
