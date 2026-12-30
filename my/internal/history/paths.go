package history

import (
	"errors"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"syscall"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/lines"
)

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
