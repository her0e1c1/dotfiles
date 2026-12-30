package history

import (
	"context"
	"errors"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"regexp"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/lines"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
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

func Commands() ([]string, error) {
	h, err := bashCommands.read(false)
	if err != nil {
		return nil, err
	}
	return h.keys(), nil
}

func commandHistory() *cobra.Command {
	h := bashCommands
	var startup bool
	clean := h.cleanUp(func(path string) error {
		if shell.Enabled() {
			return shell.Action("history-append")
		}
		return cleanCommandFile(path, startup)
	})
	clean.Short = "Trim commands and keep the newest copy of each, leaving #0 entries intact"
	clean.Flags().BoolVar(&startup, "startup", false, fmt.Sprintf(
		"Clean as the shell startup does: mark undated lines with #0 and keep them intact, "+
			"and leave the file alone unless it needs #0 marks or has %d duplicates", startupDuplicateLimit))
	return cli.WithDefault(&cobra.Command{
		Use:   "command [--] [query]",
		Short: "Pick a command from the Bash history and copy it, or search and edit the history",
		Long: "Without an action, pick a command from the Bash history in fzf and copy it without running it, like copy. " +
			"List prints the history. Use -- before a query equal to an action name.",
		Example: "  my hc git\n  my hc list git\n  my hc -- clean",
	}, h.copy(), h.list(), h.edit(), h.remove(), clean, purgeCommand(h), pickCommand())
}

func pickCommand() *cobra.Command {
	const minCommandBytes = 5
	var stdin, insert bool
	cmd := &cobra.Command{
		Use:   "pick [--] [query]",
		Short: "Pick a command of at least five bytes in fzf and print it for editing",
		RunE: func(cmd *cobra.Command, words []string) error {
			var commands []string
			if stdin {
				data, err := io.ReadAll(os.Stdin)
				if err != nil {
					return err
				}
				commands = liveCommands(string(data))
			} else {
				var err error
				commands, err = Commands()
				if err != nil {
					return err
				}
			}
			commands = slices.DeleteFunc(commands, func(s string) bool { return len(s) < minCommandBytes })
			if insert {
				words = []string{strings.Join(words, "")}
			}
			selected, err := fzf.Pick(cmd.Context(), commands, "History", words)
			if err != nil {
				return err
			}
			if insert {
				return shell.Action("readline", selected[0], "")
			}
			_, err = fmt.Println(selected[0])
			return err
		},
	}
	cmd.Flags().BoolVar(&stdin, "stdin", false, "Read the output of Bash history instead of HISTFILE")
	return shell.WithReadline(cmd, &insert)
}

func liveCommands(data string) []string {
	number := regexp.MustCompile(`(?m)^[ \t]*\d+[ *][ \t]*`)
	commands := strings.Split(number.ReplaceAllString(data, ""), "\n")
	slices.Reverse(commands)
	return lines.Unique(commands)
}

func directoryHistory() *cobra.Command {
	h := visitedDirectories
	clean := h.cleanUp(func(path string) error { return cleanPaths(path, true) })
	list := h.list()
	visits := list.RunE
	repo := list.Flags().Bool("repo", false, "List Git repositories, excluding linked worktrees")
	list.RunE = func(cmd *cobra.Command, terms []string) error {
		if *repo {
			return listRepositories(cmd, terms)
		}
		return visits(cmd, terms)
	}
	return cli.WithDefault(&cobra.Command{
		Use:   "directory [--] [query]",
		Short: "Pick a visited directory and change to it, or search and edit the visits",
		Long: "Without an action, pick another visited directory in fzf and change to it, like cd. " +
			"List prints the directories. Use -- before a query equal to an action name.",
		Example: "  my hd dotfiles\n  my hd list dotfiles\n  my hd -- clean",
	}, &cobra.Command{
		Use:   "cd [--] [query]",
		Short: "Pick another visited directory in fzf and change to it",
		RunE: func(cmd *cobra.Command, words []string) error {
			directories, err := Directories()
			if err != nil {
				return err
			}
			others := fsutil.WithoutCurrent(directories)
			selected, err := fzf.PickPath(cmd.Context(), others, "Directory", words, "--height", "100%")
			if err != nil {
				return err
			}
			return shell.ChangeDirectory(selected, true)
		},
	}, list, h.edit(), h.copy(), h.remove(), clean, purgeCommand(h))
}

func fileHistory() *cobra.Command {
	h := openedFiles
	clean := h.cleanUp(func(path string) error { return cleanPaths(path, false) })
	return cli.WithDefault(&cobra.Command{
		Use:   "file [--] [query]",
		Short: "Pick a recent file and open it in $EDITOR, or search and edit the opened files",
		Long: "Without an action, pick a recent file in fzf and open it in $EDITOR, like open. " +
			"List prints the files. Use -- before a query equal to an action name.",
		Example: "  my hf notes\n  my hf list notes\n  my hf -- clean",
	}, &cobra.Command{
		Use:   "open [--] [query]",
		Short: "Pick a file in fzf and open it in $EDITOR",
		RunE: func(cmd *cobra.Command, words []string) error {
			return openRecentFile(cmd.Context(), words)
		},
	}, h.list(), h.edit(), h.copy(), h.remove(), clean, purgeCommand(h))
}

func openRecentFile(ctx context.Context, words []string) error {
	files, err := Files()
	if err != nil {
		return err
	}
	selected, err := fzf.PickPath(ctx, files, "File", words)
	if err != nil {
		return err
	}
	return OpenFile(ctx, selected, "")
}

func (h kind) list() *cobra.Command {
	return &cobra.Command{
		Use:   "list [flags] [--] [term ...]",
		Short: "Print the entries that contain every term, newest first",
		Args:  validTerms,
		RunE: func(_ *cobra.Command, terms []string) error {
			entries, err := h.read(false)
			if err != nil {
				return err
			}
			_, err = listHistory(entries.keys(), terms, "")
			return err
		},
	}
}

func (h kind) edit() *cobra.Command {
	return &cobra.Command{
		Use:   "edit",
		Short: "Open the history file in $EDITOR",
		Args:  cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error {
			path, err := h.path()
			if err != nil {
				return err
			}
			return shell.Edit(cmd.Context(), editorFileArgs(path, "")...)
		},
	}
}

func copyPicked(ctx context.Context, rows, words []string) error {
	selected, err := fzf.Pick(ctx, rows, "copy", words)
	if err != nil {
		return err
	}
	return shell.Copy(ctx, strings.NewReader(selected[0]))
}

func (h kind) copy() *cobra.Command {
	return &cobra.Command{
		Use:   "copy [--] [query]",
		Short: "Pick an entry in fzf and copy it to the clipboard",
		RunE: func(cmd *cobra.Command, words []string) error {
			entries, err := h.read(false)
			if err != nil {
				return err
			}
			return copyPicked(cmd.Context(), entries.keys(), words)
		},
	}
}

func (h kind) remove() *cobra.Command {
	var all bool
	command := &cobra.Command{
		Use:   "rm [flags] [--] [query]",
		Short: "Confirm and remove history entries" + fzf.MultiSelectHelp,
		Long: `Use Tab to select multiple entries in fzf, or --all to select every match.
Both ask for confirmation before removing entries.`,
		Args: func(cmd *cobra.Command, words []string) error {
			if !all {
				return nil
			}
			if strings.TrimSpace(strings.Join(words, "")) == "" {
				return errors.New("--all needs a search term")
			}
			return validTerms(cmd, words)
		},
		RunE: func(cmd *cobra.Command, words []string) error {
			entries, err := h.read(true)
			if err != nil {
				return err
			}
			var selected []string
			if all {
				selected, err = listHistory(entries.keys(), words, "")
			} else {
				selected, err = fzf.Pick(cmd.Context(), entries.keys(), "rm", words, "--multi", "--header", fzf.MarkHeader)
			}
			if err != nil || len(selected) == 0 {
				return err
			}
			return entries.delete(selected)
		},
	}
	command.Flags().BoolVar(&all, "all", false, "Print the entries that contain every word and remove them without fzf")
	return command
}

func (h kind) cleanUp(clean func(string) error) *cobra.Command {
	return &cobra.Command{
		Use:   "clean",
		Short: "Remove duplicates, and paths that no longer exist",
		Args:  cobra.NoArgs,
		RunE: func(*cobra.Command, []string) error {
			path, err := h.path()
			if err != nil {
				return err
			}
			return clean(path)
		},
	}
}

func cleanCommandFile(path string, startup bool) error {
	file, err := readHistory(path, true, !startup)
	if err != nil {
		return err
	}
	return fsutil.WithLock(file.path, func() error {
		if file, err = readHistory(file.path, true, !startup); err != nil {
			return err
		}
		return cleanCommands(file.path, file.data, file.entries, startup)
	})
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

func (h historyFile) delete(selected []string) error {
	kept, count := h.without(selected)
	confirmed, err := process.Confirm(fmt.Sprintf("Delete %d matching history %s? [y/N] ", count, entryNoun(count)))
	if err != nil || !confirmed {
		return err
	}
	return h.rewrite(kept)
}

func (h historyFile) rewrite(kept string) error {
	return fsutil.WithLock(h.path, func() error { return rewrite(h.path, h.data, kept) })
}

func entryNoun(count int) string {
	if count == 1 {
		return "entry"
	}
	return "entries"
}
