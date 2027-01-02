package snippet

import (
	"context"
	"errors"
	"fmt"
	"os"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/history"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"github.com/her0e1c1/dotfiles/my/internal/util/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"github.com/spf13/cobra"
)

const (
	newAction    = "new"
	editAction   = "edit"
	removeAction = "rm"
)

func Command(pick fzf.Picker, sh shell.Shell) *cobra.Command {
	var insert bool
	cmd := shell.WithReadline(sh, &cobra.Command{
		Use:     "snippet [name]",
		Aliases: []string{"s"},
		Short:   "Build a command, search saved Bash history or run a local favorite",
		Long: `Pick a favorite to run it, or press Ctrl-E to change just this run.
Enter on a history entry opens it for editing. Ctrl-S explicitly saves changes.
Use my snippet --insert in a Bash binding to start from the current input line.
History entries come from HISTFILE.

In the editor use Ctrl-E for the command, Ctrl-T to turn arguments into fields,
or type {name} directly in an argument. Press Ctrl-D to add a field or change
the selected field's source. Leave it blank for free input, or use:
  dev|stg|prod                           pick a value
  $(git branch --show-current)           refresh on each run
  $(git tag --sort=-version:refname | fzf)  choose a line once
Inside a source, type {name} or press Ctrl-T to insert a field reference.
Changing a parent or its rule clears dependent selections. Use my snippet edit NAME
to choose again. Rules are shared by command prefix and field name. Starting
again from that prefix offers the saved template without its selected values.

Ctrl-R runs once. Ctrl-X saves and runs. Ctrl-Y copies the resolved line.
From a Readline binding, Tab inserts it for review. Press Tab again in Bash to complete it.

Use only trusted commands and sources. These run as Bash code in a child
shell in the current directory and environment. Use executable names in
place of interactive aliases. Your current cloud target applies at run time.
Favorites, rules and recent choices live in ~/.config/my/snippets.json.
Avoid saving secrets. No sync or account is required.`,
		Example: "  my snippet new gcp\n  my snippet new kubectl logs\n  my snippet edit deploy\n  my snippet deploy",
		Args:    cobra.MaximumNArgs(1),
		RunE: opening(pick, sh, &insert, func(ctx context.Context, e *editor, args []string) error {
			return e.start(ctx, args)
		}),
	}, &insert)
	cmd.AddCommand(subcommands(pick, sh, &insert)...)
	return cmd
}

func subcommands(pick fzf.Picker, sh shell.Shell, insert *bool) []*cobra.Command {
	newCommand := &cobra.Command{
		Use:   newAction + " [command [args...]]",
		Short: "Build a command from a saved template or free input",
		Args:  cobra.ArbitraryArgs,
		RunE: opening(pick, sh, insert, func(ctx context.Context, e *editor, args []string) error {
			e.newLine(commandLine(args))
			return e.edit(ctx)
		}),
	}
	newCommand.Flags().SetInterspersed(false)
	return []*cobra.Command{
		newCommand,
		{
			Use:   editAction + " [name]",
			Short: "Edit a favorite for one run or save the changes",
			Args:  cobra.MaximumNArgs(1),
			RunE: opening(pick, sh, insert, func(ctx context.Context, e *editor, args []string) error {
				if err := e.load(ctx, args); err != nil {
					return err
				}
				return e.edit(ctx)
			}),
		},
		{
			Use:   removeAction + " [name]",
			Short: "Confirm and remove a favorite, keeping shared sources",
			Args:  cobra.MaximumNArgs(1),
			RunE: opening(pick, sh, insert, func(ctx context.Context, e *editor, args []string) error {
				if err := e.load(ctx, args); err != nil {
					return err
				}
				return e.remove()
			}),
		},
	}
}

type editor struct {
	sh     shell.Shell
	pick   fzf.Picker
	book   *book
	item   snippet
	name   string
	insert bool
}

func opening(
	pick fzf.Picker, sh shell.Shell, insert *bool, run func(ctx context.Context, e *editor, args []string) error,
) func(*cobra.Command, []string) error {
	return func(cmd *cobra.Command, args []string) error {
		book, err := readBook()
		if err != nil {
			return err
		}
		e := &editor{}
		e.pick, e.sh = pick, sh
		e.book, e.insert = book, *insert
		e.item.Values = make(map[string]string)
		return run(cmd.Context(), e, args)
	}
}

func (e *editor) start(ctx context.Context, args []string) error {
	switch {
	case e.insert && strings.TrimSpace(strings.Join(args, "")) != "":
		e.newLine(strings.Join(args, ""))
		return e.edit(ctx)
	case e.insert || len(args) == 0:
		return e.browse(ctx)
	}
	if err := e.load(ctx, args); err != nil {
		return err
	}
	return e.finish(ctx, runKey, false)
}

func commandLine(args []string) string {
	var line strings.Builder
	for i, arg := range args {
		if i > 0 {
			line.WriteString(" ")
		}
		from := 0
		for _, slot := range literalSlots(arg, 0, len(arg), false) {
			if from < slot.start {
				line.WriteString(quoteWord(arg[from:slot.start]))
			}
			line.WriteString(arg[slot.start:slot.end])
			from = slot.end
		}
		if from < len(arg) || arg == "" {
			line.WriteString(quoteWord(arg[from:]))
		}
	}
	return line.String()
}

func quoteWord(arg string) string {
	if arg == "" || shell.NeedsEscape(strings.ReplaceAll(arg, "=", "")) {
		return shell.Quote(arg)
	}
	return arg
}

func (e *editor) newLine(line string) {
	e.item.Line = line
	if r := e.book.Commands[strings.TrimSpace(line)]; line != "" && r != nil && r.Template != "" {
		e.item.Line = r.Template
	}
}

func (e *editor) load(ctx context.Context, args []string) error {
	if len(args) == 0 {
		name, err := e.pick.One(ctx, e.book.names(), fzf.History("Favorite", "choose", nil))
		if err != nil {
			return err
		}
		args = []string{name}
	}
	e.name = args[0]
	item, err := e.book.favorite(e.name)
	if err != nil {
		return err
	}
	e.item = item
	return nil
}

func (e *editor) remove() error {
	ok, err := process.Confirm(fmt.Sprintf("Remove %q? [y/N] ", e.name))
	if !ok || err != nil {
		return err
	}
	delete(e.book.Favorites, e.name)
	return e.book.write()
}

func commandHistory() ([]string, error) {
	if !fsutil.RegularFile(os.Getenv("HISTFILE")) {
		return nil, nil
	}
	return history.Commands()
}

func (e *editor) browse(ctx context.Context) error {
	commands, err := commandHistory()
	if err != nil {
		return err
	}
	names := e.book.names()
	rows := make([]string, 0, len(names)+len(commands)+1)
	for _, name := range names {
		rows = append(rows, "★ "+name+"    "+e.book.Favorites[name].Line)
	}
	rows = append(rows, "+ New command")
	for _, line := range commands {
		rows = append(rows, "History   "+line)
	}
	menu := fzf.Records("Snippets", "run favorite / edit history")
	menu.Keys = []fzf.Key{fzf.Bind(editKey, "edit"), fzf.Bind(saveKey, "save")}
	i, key, err := e.menu(ctx, menu, rows)
	if err != nil {
		return err
	}
	switch {
	case i < len(names):
		if err := e.load(ctx, names[i:i+1]); err != nil {
			return err
		}
		if key == "" {
			return e.finish(ctx, runKey, false)
		}
	case i > len(names):
		e.item.Line = commands[i-len(names)-1]
		if key == saveKey {
			return e.finish(ctx, saveKey, true)
		}
	}
	return e.edit(ctx)
}

func (e *editor) save(ctx context.Context, fields []fieldSpec) error {
	name, err := e.input(ctx, "Favorite name", e.name, nil)
	if err != nil {
		return err
	}
	name = strings.TrimSpace(name)
	reserved := []string{newAction, editAction, removeAction, "help"}
	if name == "" || strings.HasPrefix(name, "-") || slices.Contains(reserved, name) {
		return errors.New("choose a nonempty favorite name different from a subcommand")
	}
	if _, exists := e.book.Favorites[name]; exists && name != e.name {
		return fmt.Errorf("favorite %q already exists, use my snippet edit", name)
	}
	if len(fields) > 0 {
		e.book.rules(e.item.Line).Template = e.item.Line
	}
	e.book.Favorites[name] = e.item.saved(fields)
	return e.book.write()
}
