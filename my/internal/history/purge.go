package history

import (
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"slices"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

func purgeCommand(kinds ...kind) *cobra.Command {
	scope := "command, directory and file histories"
	if len(kinds) == 1 {
		scope = string(kinds[0]) + " history"
	}
	short := "Clear the " + scope + " after confirmation"
	long := short + ".\nShow saved entry counts and paths without printing the entries."
	if slices.Contains(kinds, bashCommands) {
		long += `
Clear HISTFILE and, with my init bash, the calling shell's history.
Other shells keep their in-memory history.`
	}
	if slices.Contains(kinds, visitedDirectories) {
		long += `
This also clears the visits used by my hr. The prompt hook records
the current directory again at the next prompt.`
	}
	if slices.Contains(kinds, visitedDirectories) || slices.Contains(kinds, openedFiles) {
		long += "\nKeep the files, directories and Git reflogs intact."
	}
	return &cobra.Command{
		Use:   cli.PurgeAction,
		Short: short,
		Long:  long,
		Args:  cobra.NoArgs,
		RunE: func(*cobra.Command, []string) error {
			return purgeHistories(kinds)
		},
	}
}

func purgeTargets(kinds []kind) ([]historyFile, string, error) {
	var files []historyFile
	var preview []byte
	for _, h := range kinds {
		path, err := h.path()
		if err != nil {
			return nil, "", err
		}
		if h != bashCommands && !filepath.IsAbs(path) {
			return nil, "", errors.New("HOME must be an absolute path to purge path histories")
		}
		if _, statErr := os.Stat(path); os.IsNotExist(statErr) {
			continue
		}
		file, err := readHistory(path, h == bashCommands, false)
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

func purgeHistories(kinds []kind) error {
	files, preview, err := purgeTargets(kinds)
	if err != nil {
		return err
	}
	clearShell := shell.Enabled() && slices.Contains(kinds, bashCommands)
	if clearShell {
		preview += "This will also clear the calling Bash shell's history.\n"
	}
	if preview == "" {
		_, err = fmt.Println("No history to purge.")
		return err
	}
	ok, err := process.Confirm(preview + "Clear this history? [y/N] ")
	if err != nil || !ok {
		return err
	}
	for _, file := range files {
		if err := file.rewrite(""); err != nil {
			return fmt.Errorf("clear %q: %w", file.path, err)
		}
	}
	if clearShell {
		return shell.Action("history-clear")
	}
	return nil
}
