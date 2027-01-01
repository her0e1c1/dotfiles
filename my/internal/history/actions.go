package history

import (
	"context"
	"errors"
	"fmt"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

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

func copyPicked(ctx context.Context, pick picker.Picker, rows, words []string) error {
	selected, err := picker.One(ctx, pick, picker.Strings(rows), picker.History("copy", words))
	if err != nil {
		return err
	}
	return shell.Copy(ctx, strings.NewReader(selected))
}

func (h kind) copy(pick picker.Picker) *cobra.Command {
	return &cobra.Command{
		Use:   "copy [--] [query]",
		Short: "Pick an entry in fzf and copy it to the clipboard",
		RunE: func(cmd *cobra.Command, words []string) error {
			entries, err := h.read(false)
			if err != nil {
				return err
			}
			return copyPicked(cmd.Context(), pick, entries.keys(), words)
		},
	}
}

func (h kind) remove(pick picker.Picker) *cobra.Command {
	var all bool
	command := &cobra.Command{
		Use:   "rm [flags] [--] [query]",
		Short: "Confirm and remove history entries" + picker.MultiSelectHelp,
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
				menu := picker.History("rm", words)
				menu.Header = picker.MarkHeader
				selected, err = picker.Many(cmd.Context(), pick, picker.Strings(entries.keys()), menu)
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

func (h historyFile) delete(selected []string) error {
	kept, count := h.without(selected)
	confirmed, err := process.Confirm(fmt.Sprintf("Delete %d matching history %s? [y/N] ", count, entryNoun(count)))
	if err != nil || !confirmed {
		return err
	}
	return h.rewrite(kept)
}

func entryNoun(count int) string {
	if count == 1 {
		return "entry"
	}
	return "entries"
}
