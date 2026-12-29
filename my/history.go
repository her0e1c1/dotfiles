package main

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

	"github.com/spf13/cobra"
)

type history string

const (
	bashCommands       history = "command"
	visitedDirectories history = "directory"
	openedFiles        history = "file"
)

func (h history) path() (string, error) {
	switch h {
	case bashCommands:
		if path := os.Getenv("HISTFILE"); path != "" {
			return path, nil
		}
		return "", errors.New("HISTFILE is empty or unset")
	case visitedDirectories:
		return directoryHistoryPath(), nil
	case openedFiles:
		return fileHistoryPath(), nil
	default:
		return "", fmt.Errorf("unknown history %q", h)
	}
}

func (h history) read(editing bool) (historyFile, error) {
	path, err := h.path()
	if err != nil {
		return historyFile{}, err
	}
	return readHistory(path, h == bashCommands, editing)
}

func commandHistory() *cobra.Command {
	h := bashCommands
	var startup bool
	clean := h.cleanUp(func(path string) error {
		if shell != nil {
			return shellAction("history-append")
		}
		return cleanCommandFile(path, startup)
	})
	clean.Short = "Trim commands and keep the newest copy of each, leaving #0 entries intact"
	clean.Flags().BoolVar(&startup, "startup", false, fmt.Sprintf(
		"Clean as the shell startup does: mark undated lines with #0 and keep them intact, "+
			"and leave the file alone unless it needs #0 marks or has %d duplicates", startupDuplicateLimit))
	return withDefault(&cobra.Command{
		Use:   "command [--] [query]",
		Short: "Pick a command from the Bash history and copy it, or search and edit the history",
		Long: "Without an action, pick a command from the Bash history in fzf and copy it without running it, like copy. " +
			"List prints the history. Use -- before a query equal to an action name.",
		Example: "  my hc git\n  my hc list git\n  my hc -- clean",
	}, h.copy(), h.list(), h.edit(), h.remove(), clean, historyPurgeCommand(h), h.pickCommand())
}

func (h history) pickCommand() *cobra.Command {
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
				entries, err := h.read(false)
				if err != nil {
					return err
				}
				commands = entries.keys()
			}
			commands = slices.DeleteFunc(commands, func(s string) bool { return len(s) < minCommandBytes })
			if insert {
				words = []string{strings.Join(words, "")}
			}
			selected, err := pick(cmd.Context(), commands, "History", words)
			if err != nil {
				return err
			}
			if insert {
				return shellAction("readline", selected[0], "")
			}
			_, err = fmt.Println(selected[0])
			return err
		},
	}
	cmd.Flags().BoolVar(&stdin, "stdin", false, "Read the output of Bash history instead of HISTFILE")
	return withReadline(cmd, &insert)
}

func liveCommands(data string) []string {
	number := regexp.MustCompile(`(?m)^[ \t]*\d+[ *][ \t]*`)
	commands := strings.Split(number.ReplaceAllString(data, ""), "\n")
	slices.Reverse(commands)
	return unique(commands)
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
	return withDefault(&cobra.Command{
		Use:   "directory [--] [query]",
		Short: "Pick a visited directory and change to it, or search and edit the visits",
		Long: "Without an action, pick another visited directory in fzf and change to it, like cd. " +
			"List prints the directories. Use -- before a query equal to an action name.",
		Example: "  my hd dotfiles\n  my hd list dotfiles\n  my hd -- clean",
	}, &cobra.Command{
		Use:   "cd [--] [query]",
		Short: "Pick another visited directory in fzf and change to it",
		RunE: func(cmd *cobra.Command, words []string) error {
			directories, err := existingPaths(directoryHistoryPath(), true)
			if err != nil {
				return err
			}
			selected, err := pickPath(cmd.Context(), withoutCurrent(directories), "Directory", words, "--height", "100%")
			if err != nil {
				return err
			}
			return changeDirectory(selected, true)
		},
	}, list, h.edit(), h.copy(), h.remove(), clean, historyPurgeCommand(h))
}

func fileHistory() *cobra.Command {
	h := openedFiles
	clean := h.cleanUp(func(path string) error { return cleanPaths(path, false) })
	return withDefault(&cobra.Command{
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
	}, h.list(), h.edit(), h.copy(), h.remove(), clean, historyPurgeCommand(h))
}

func openRecentFile(ctx context.Context, words []string) error {
	files, err := existingPaths(fileHistoryPath(), false)
	if err != nil {
		return err
	}
	selected, err := pickPath(ctx, files, "File", words)
	if err != nil {
		return err
	}
	return openFile(ctx, selected, "")
}

func (h history) list() *cobra.Command {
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

func (h history) edit() *cobra.Command {
	return &cobra.Command{
		Use:   "edit",
		Short: "Open the history file in $EDITOR",
		Args:  cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error {
			path, err := h.path()
			if err != nil {
				return err
			}
			return edit(cmd.Context(), editorFileArgs(path, "")...)
		},
	}
}

func (h history) copy() *cobra.Command {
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

func (h history) remove() *cobra.Command {
	var all bool
	command := &cobra.Command{
		Use:   "rm [flags] [--] [query]",
		Short: "Confirm and remove history entries" + multiSelectHelp,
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
				selected, err = pick(cmd.Context(), entries.keys(), "rm", words, "--multi", "--header", markHeader)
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

func (h history) cleanUp(clean func(string) error) *cobra.Command {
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
	return withHistoryLock(file.path, func() error {
		if file, err = readHistory(file.path, true, !startup); err != nil {
			return err
		}
		return cleanCommands(file.path, file.data, file.entries, startup)
	})
}

func pickPath(ctx context.Context, paths []string, label string, words []string, options ...string) (string, error) {
	if len(paths) == 0 {
		return "", errNoHistory
	}
	args := []string{
		"--prompt", label + " > ", "--query", strings.Join(words, " "),
		"--scheme=path", "--tiebreak=pathname,index", "--keep-right", "--filepath-word",
	}
	selected, err := fzf(ctx, paths, "\n", append(args, options...)...)
	if err != nil {
		return "", err
	}
	return selected[0], nil
}

type historyFile struct {
	path          string
	data          []byte
	entries       []record
	holdsCommands bool
}

func readHistory(file string, commands, editing bool) (historyFile, error) {
	path, err := filepath.EvalSymlinks(file)
	if err != nil || !regularFile(path) {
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
	return unique(keys)
}

func (h historyFile) delete(selected []string) error {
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
	confirmed, err := confirm(fmt.Sprintf("Delete %d matching history %s? [y/N] ", count, entryNoun(count)))
	if err != nil || !confirmed {
		return err
	}
	return h.rewrite(kept.String())
}

func (h historyFile) rewrite(kept string) error {
	return withHistoryLock(h.path, func() error { return rewrite(h.path, h.data, kept) })
}

func unique(values []string) []string {
	seen := make(map[string]bool)
	var result []string
	for _, v := range values {
		if v != "" && !seen[v] {
			seen[v] = true
			result = append(result, v)
		}
	}
	return result
}

func entryNoun(count int) string {
	if count == 1 {
		return "entry"
	}
	return "entries"
}
