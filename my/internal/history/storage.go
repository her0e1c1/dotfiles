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
	"github.com/her0e1c1/dotfiles/my/internal/process"
)

type Kind string

const (
	BashCommands       Kind = "command"
	VisitedDirectories Kind = "directory"
	OpenedFiles        Kind = "file"
)

func (h Kind) Path() (string, error) {
	switch h {
	case BashCommands:
		if path := os.Getenv("HISTFILE"); path != "" {
			return path, nil
		}
		return "", errors.New("HISTFILE is empty or unset")
	case VisitedDirectories:
		return directoryPath(), nil
	case OpenedFiles:
		return filePath(), nil
	default:
		return "", fmt.Errorf("unknown history %q", h)
	}
}

func (h Kind) Read(editing bool) (File, error) {
	path, err := h.Path()
	if err != nil {
		return File{}, err
	}
	return readHistory(path, h == BashCommands, editing)
}

type record struct {
	key, raw string
}

type File struct {
	path          string
	data          []byte
	entries       []record
	holdsCommands bool
}

func readHistory(file string, commands, editing bool) (File, error) {
	path, err := filepath.EvalSymlinks(file)
	if err != nil || !fsutil.RegularFile(path) {
		return File{}, fmt.Errorf("No history file at %s", file)
	}
	data, err := os.ReadFile(path)
	if err != nil {
		return File{}, err
	}
	entries, err := records(string(data), commands, editing)
	return File{path, data, entries, commands}, err
}

func (h File) Keys() []string {
	keys := make([]string, len(h.entries))
	for i, entry := range h.entries {
		keys[i] = entry.key
	}
	if h.holdsCommands {
		slices.Reverse(keys)
	}
	return lines.Unique(keys)
}

func (h File) Delete(selected []string) error {
	kept, count := h.without(selected)
	confirmed, err := process.Confirm(fmt.Sprintf("Delete %d matching history %s? [y/N] ", count, entryNoun(count)))
	if err != nil || !confirmed {
		return err
	}
	return h.rewrite(kept)
}

func (h File) without(selected []string) (string, int) {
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

func (h File) rewrite(kept string) error {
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

func entryNoun(count int) string {
	if count == 1 {
		return "entry"
	}
	return "entries"
}
