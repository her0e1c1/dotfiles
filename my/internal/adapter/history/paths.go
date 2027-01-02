package history

import (
	"errors"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"syscall"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/filesystem"
	"github.com/her0e1c1/dotfiles/my/internal/core/lines"
)

type PathList struct {
	file        string
	directories bool
}

func VisitedDirectories() PathList {
	return PathList{file: ".config/my/dirs", directories: true}
}

func OpenedFiles() PathList {
	return PathList{file: ".config/my/files", directories: false}
}

func Directories() ([]string, error) {
	return VisitedDirectories().Existing()
}

func Files() ([]string, error) {
	return OpenedFiles().Existing()
}

func (l PathList) Path() (string, error) {
	return filesystem.InHome(l.file), nil
}

func (l PathList) Entries() ([]string, error) {
	h, err := l.read()
	if err != nil {
		return nil, err
	}
	return l.entries(h), nil
}

func (l PathList) Existing() ([]string, error) {
	if !filesystem.RegularFile(filesystem.InHome(l.file)) {
		return nil, nil
	}
	entries, err := l.Entries()
	if err != nil {
		return nil, err
	}
	return existing(entries, l.directories), nil
}

func (l PathList) Remove(values Selection, confirm func(int) (bool, error)) error {
	h, err := l.read()
	if err != nil {
		return err
	}
	return h.remove(l.entries(h), values, confirm)
}

func (l PathList) Clear() (Clearing, error) {
	path := filesystem.InHome(l.file)
	if !filepath.IsAbs(path) {
		return Clearing{Path: "", Count: 0, Apply: nil}, errors.New("HOME must be an absolute path to purge path histories")
	}
	return clearing(path, false)
}

func matchesPath(path string, directories bool) (bool, error) {
	info, err := os.Stat(path)
	if os.IsNotExist(err) || errors.Is(err, syscall.ENOTDIR) {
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

func (l PathList) Clean() error {
	path := filesystem.InHome(l.file)
	if !filesystem.RegularFile(path) {
		return nil
	}
	path, err := filepath.EvalSymlinks(path)
	if err != nil {
		return err
	}
	return filesystem.WithLock(path, func() error {
		h, err := readHistory(path, false, false)
		if err != nil {
			return err
		}
		var kept strings.Builder
		for _, entry := range l.entries(h) {
			matches, err := matchesPath(entry, l.directories)
			if err != nil {
				return err
			}
			if matches {
				kept.WriteString(entry + "\n")
			}
		}
		return filesystem.ReplaceFile(path, kept.String(), h.data, 0o600)
	})
}

func RecordVisit(path string) error {
	if filesystem.RegularFile(path) {
		return OpenedFiles().Add(path)
	}
	return VisitedDirectories().Add(path)
}

func (l PathList) Add(value string) error {
	path := filesystem.InHome(l.file)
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
	return filesystem.WithLock(path, func() error {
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
		return filesystem.ReplaceFile(path, updated.String(), nil, 0o600)
	})
}

func (l PathList) read() (historyFile, error) {
	return readHistory(filesystem.InHome(l.file), false, false)
}

func (PathList) entries(h historyFile) []string {
	return lines.Unique(h.keys())
}
