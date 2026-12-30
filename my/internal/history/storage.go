package history

import (
	"bytes"
	"errors"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/lines"
)

type kind string

const (
	bashCommands       kind = "command"
	visitedDirectories kind = "directory"
	openedFiles        kind = "file"
)

func (h kind) path() (string, error) {
	switch h {
	case bashCommands:
		if path := os.Getenv("HISTFILE"); path != "" {
			return path, nil
		}
		return "", errors.New("HISTFILE is empty or unset")
	case visitedDirectories:
		return directoryPath(), nil
	case openedFiles:
		return filePath(), nil
	default:
		return "", fmt.Errorf("unknown history %q", h)
	}
}

func (h kind) read(editing bool) (historyFile, error) {
	path, err := h.path()
	if err != nil {
		return historyFile{}, err
	}
	return readHistory(path, h == bashCommands, editing)
}

type record struct {
	key, raw string
}

type historyFile struct {
	path          string
	data          []byte
	entries       []record
	holdsCommands bool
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
	return historyFile{path, data, entries, commands}, err
}

func (h historyFile) keys() []string {
	keys := make([]string, len(h.entries))
	for i, entry := range h.entries {
		keys[i] = entry.key
	}
	if h.holdsCommands {
		slices.Reverse(keys)
	}
	return lines.Unique(keys)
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
