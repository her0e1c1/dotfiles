package history

import (
	"errors"
	"fmt"
	"os"
	"path/filepath"
)

func PurgeTargets(kinds []Kind) ([]File, string, error) {
	var files []File
	var preview []byte
	for _, h := range kinds {
		path, err := h.Path()
		if err != nil {
			return nil, "", err
		}
		if h != BashCommands && !filepath.IsAbs(path) {
			return nil, "", errors.New("HOME must be an absolute path to purge path histories")
		}
		if _, statErr := os.Stat(path); os.IsNotExist(statErr) {
			continue
		}
		file, err := readHistory(path, h == BashCommands, false)
		if err != nil {
			return nil, "", err
		}
		if len(file.data) == 0 {
			continue
		}
		count := len(file.entries)
		preview = fmt.Appendf(preview, "%s  %d %s  %q\n", h, count, entryNoun(count), file.path)
		files = append(files, file)
	}
	return files, string(preview), nil
}

func (h File) Clear() error {
	if err := h.rewrite(""); err != nil {
		return fmt.Errorf("clear %q: %w", h.path, err)
	}
	return nil
}
