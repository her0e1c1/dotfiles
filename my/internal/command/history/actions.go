package historycmd

import (
	"context"
	"errors"
	"fmt"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/history"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/util/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"github.com/spf13/cobra"
)

type source struct {
	entries  func(ctx context.Context, all bool) (entries []string, current string, err error)
	allUsage string
	open     *opener
}

type opener struct {
	name, short string
	others      func(entries []string, current string) []string
	menu        func(words []string) *fzf.Menu
	use         func(ctx context.Context, selected string) error
}

func (c commands) browse(parent *cobra.Command, s source, others ...*cobra.Command) *cobra.Command {
	list, copyEntry := s.list(), s.copy(c.pick)
	if s.open == nil {
		return cli.WithDefault(parent, copyEntry, append(others, list)...)
	}
	cli.WithDefault(parent, s.command(c.pick), append(others, list, copyEntry)...)
	if s.open.name != "go" {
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

func (s source) copy(pick fzf.Picker) *cobra.Command {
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
			selected, err := pick.One(ctx, entries, fzf.History("copy", "copy", words))
			if err != nil {
				return err
			}
			return desktop.Copy(ctx, strings.NewReader(selected))
		},
	}, &all)
}

func (s source) pick(ctx context.Context, pick fzf.Picker, words []string) error {
	entries, current, err := s.entries(ctx, true)
	if err != nil {
		return err
	}
	entries = s.open.others(entries, current)
	result, err := pick.Choose(ctx, entries, s.open.menu(words))
	if err != nil {
		return err
	}
	selected := entries[result.Indices[0]]
	if result.Key == fzf.CopyKey {
		return desktop.Copy(ctx, strings.NewReader(selected))
	}
	return s.open.use(ctx, selected)
}

func (s source) command(pick fzf.Picker) *cobra.Command {
	cmd := &cobra.Command{
		Use:   s.open.name + " [--] [query]",
		Short: s.open.short,
		RunE: func(cmd *cobra.Command, words []string) error {
			return s.pick(cmd.Context(), pick, words)
		},
	}
	if s.open.name == "go" {
		cmd.Long = s.open.short + ". Ctrl-V previews the selection. Ctrl-Y copies it and exits."
	}
	return cmd
}

func listed(read func() ([]string, error)) func(context.Context, bool) ([]string, string, error) {
	return func(context.Context, bool) ([]string, string, error) {
		entries, err := read()
		return entries, "", err
	}
}

func otherDirectories(directories []string, _ string) []string {
	return fsutil.WithoutCurrent(directories)
}

type target struct {
	history.History

	name                                 string
	clearsShell, feedsRepositories, keep bool
}

func commandTarget() target {
	return target{
		History: history.BashHistory{}, name: "command", clearsShell: true, feedsRepositories: false, keep: false,
	}
}

func directoryTarget() target {
	return target{
		History: history.VisitedDirectories(), name: "directory", clearsShell: false, feedsRepositories: true, keep: true,
	}
}

func fileTarget() target {
	return target{
		History: history.OpenedFiles(), name: "file", clearsShell: false, feedsRepositories: false, keep: true,
	}
}

func (t target) edit(sh shell.Shell) *cobra.Command {
	return &cobra.Command{
		Use:   "edit",
		Short: "Open the history file in $EDITOR",
		Args:  cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error {
			path, err := t.Path()
			if err != nil {
				return err
			}
			return sh.Edit(cmd.Context(), history.EditorFileArgs(path, "")...)
		},
	}
}

func (t target) remove(pick fzf.Picker) *cobra.Command {
	var matching bool
	command := &cobra.Command{
		Use:   "rm [flags] [--] [query]",
		Short: "Confirm and remove history entries" + fzf.MultiSelectHelp,
		Long: `Use Tab to select multiple entries in fzf, or --matching to select every match.
Both ask for confirmation before removing entries.`,
		Args: func(cmd *cobra.Command, words []string) error {
			if !matching {
				return nil
			}
			if strings.TrimSpace(strings.Join(words, "")) == "" {
				return errors.New("--matching needs a search term")
			}
			return validTerms(cmd, words)
		},
		RunE: func(cmd *cobra.Command, words []string) error {
			return t.Remove(func(entries []string) ([]string, error) {
				if matching {
					return listHistory(entries, words, "")
				}
				return pick.Many(cmd.Context(), entries, fzf.History("rm", "prompt for confirmation", words))
			}, confirmRemoval)
		},
	}
	command.Flags().BoolVar(&matching, "matching", false,
		"Print the entries that contain every word and remove them without fzf")
	return command
}

func (t target) cleanUp() *cobra.Command {
	return &cobra.Command{
		Use:   "clean",
		Short: "Remove duplicates, and paths that no longer exist",
		Args:  cobra.NoArgs,
		RunE:  func(*cobra.Command, []string) error { return t.Clean() },
	}
}

func confirmRemoval(count int) (bool, error) {
	return process.Confirm(fmt.Sprintf("Delete %d matching history %s? [y/N] ", count, entryNoun(count)))
}

func entryNoun(count int) string {
	if count == 1 {
		return "entry"
	}
	return "entries"
}
