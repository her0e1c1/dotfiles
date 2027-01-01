package history

import (
	"context"
	"errors"
	"fmt"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

type source struct {
	entries  func(ctx context.Context, all bool) (entries []string, current string, err error)
	allUsage string
	open     *opener
}

type opener struct {
	name, short string
	choices     func(ctx context.Context) ([]string, error)
	menu        func(words []string) *picker.Menu
	use         func(ctx context.Context, selected string) error
}

func (c commands) browse(parent *cobra.Command, s source, others ...*cobra.Command) *cobra.Command {
	list, copyEntry := s.list(), s.copy(c.pick)
	if s.open == nil {
		return cli.WithDefault(parent, copyEntry, append(others, list)...)
	}
	cli.WithDefault(parent, s.open.command(c.pick), append(others, list, copyEntry)...)
	if s.open.name != "cd" {
		return parent
	}
	return shell.WithDirectoryOutput(parent, s.open.name)
}

func (s source) withAllFlag(cmd *cobra.Command, all *bool) *cobra.Command {
	if s.allUsage != "" {
		cmd.Flags().BoolVar(all, "all", false, s.allUsage)
	}
	return cmd
}

func (s source) list() *cobra.Command {
	var all bool
	return s.withAllFlag(&cobra.Command{
		Use:   cli.ListAction + " [flags] [--] [term ...]",
		Short: "Print the entries that contain every term, newest first",
		Args:  validTerms,
		RunE: func(cmd *cobra.Command, terms []string) error {
			entries, current, err := s.entries(cmd.Context(), all)
			if err != nil {
				return err
			}
			_, err = listHistory(entries, terms, current)
			return err
		},
	}, &all)
}

func (s source) copy(pick picker.Picker) *cobra.Command {
	var all bool
	return s.withAllFlag(&cobra.Command{
		Use:   "copy [flags] [--] [query]",
		Short: "Pick an entry in fzf and copy it to the clipboard",
		RunE: func(cmd *cobra.Command, words []string) error {
			ctx := cmd.Context()
			entries, _, err := s.entries(ctx, all)
			if err != nil {
				return err
			}
			selected, err := pick.One(ctx, entries, picker.History("copy", words))
			if err != nil {
				return err
			}
			return shell.Copy(ctx, strings.NewReader(selected))
		},
	}, &all)
}

func (o opener) run(ctx context.Context, pick picker.Picker, words []string) error {
	choices, err := o.choices(ctx)
	if err != nil {
		return err
	}
	selected, err := pick.One(ctx, choices, o.menu(words))
	if err != nil {
		return err
	}
	return o.use(ctx, selected)
}

func (o opener) command(pick picker.Picker) *cobra.Command {
	return &cobra.Command{
		Use:   o.name + " [--] [query]",
		Short: o.short,
		RunE: func(cmd *cobra.Command, words []string) error {
			return o.run(cmd.Context(), pick, words)
		},
	}
}

func (h kind) source() source {
	return source{
		entries: func(context.Context, bool) ([]string, string, error) {
			entries, err := h.read(false)
			if err != nil {
				return nil, "", err
			}
			return entries.keys(), "", nil
		},
		allUsage: "",
		open:     nil,
	}
}

func (h kind) edit(sh shell.Shell) *cobra.Command {
	return &cobra.Command{
		Use:   "edit",
		Short: "Open the history file in $EDITOR",
		Args:  cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error {
			path, err := h.path()
			if err != nil {
				return err
			}
			return sh.Edit(cmd.Context(), editorFileArgs(path, "")...)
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
				selected, err = pick.Many(cmd.Context(), entries.keys(), menu)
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
