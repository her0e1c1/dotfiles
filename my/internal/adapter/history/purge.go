package history

import (
	"fmt"
	"os"
)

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
	apply := func() error {
		if err := file.rewrite(""); err != nil {
			return fmt.Errorf("clear %q: %w", file.path, err)
		}
		return nil
	}
	return Clearing{Path: file.path, Count: len(file.entries), Apply: apply}, nil
}
