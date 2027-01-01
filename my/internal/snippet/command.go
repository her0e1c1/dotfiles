package snippet

import (
	"context"
	"errors"
	"fmt"
	"os"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

const (
	newAction    = "new"
	editAction   = "edit"
	removeAction = "rm"
)

func Command(pick snippetPicker) *cobra.Command {
	var insert bool
	cmd := shell.WithReadline(&cobra.Command{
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
Inside a source, type {name} or press Ctrl-V to insert a field reference.
Changing a parent or its rule clears dependent selections. Use my s edit NAME
to choose again. Rules are shared by command prefix and field name. Starting
again from that prefix offers the saved template without its selected values.

Ctrl-R runs once. Ctrl-X saves and runs. Ctrl-Y copies the resolved line.
From a Readline binding, Tab inserts it for review. Press Tab again in Bash to complete it.

Use only trusted commands and sources. These run as Bash code in a child
shell in the current directory and environment. Use executable names in
place of interactive aliases. Your current cloud target applies at run time.
Favorites, rules and recent choices live in ~/.config/my/snippets.json.
Avoid saving secrets. No sync or account is required.`,
		Example: "  my s new gcp\n  my s new kubectl logs\n  my s edit deploy\n  my s deploy",
		Args:    cobra.MaximumNArgs(1),
		RunE: func(cmd *cobra.Command, args []string) error {
			return start(cmd.Context(), pick, "", args, insert)
		},
	}, &insert)
	for _, action := range []struct{ use, help string }{
		{"new [command [args...]]", "Build a command from a saved template or free input"},
		{"edit [name]", "Edit a favorite for one run or save the changes"},
		{"rm [name]", "Confirm and remove a favorite, keeping shared sources"},
	} {
		sub := &cobra.Command{
			Use:   action.use,
			Short: action.help,
			Args:  cobra.MaximumNArgs(1),
			RunE: func(cmd *cobra.Command, args []string) error {
				return start(cmd.Context(), pick, cmd.Name(), args, false)
			},
		}
		if sub.Name() == newAction {
			sub.Args = cobra.ArbitraryArgs
			sub.Flags().SetInterspersed(false)
		}
		cmd.AddCommand(sub)
	}
	return cmd
}

type snippetPicker interface {
	picker.Picker
	Input(ctx context.Context, prompt, text, hint string) (string, bool, error)
}

type editor struct {
	pick   snippetPicker
	book   *book
	item   snippet
	name   string
	insert bool
}

func start(ctx context.Context, pick snippetPicker, action string, args []string, insert bool) error {
	book, err := readBook()
	if err != nil {
		return err
	}
	e := &editor{}
	e.pick = pick
	e.book, e.insert = book, insert
	e.item.Values = make(map[string]string)
	switch {
	case insert && strings.TrimSpace(strings.Join(args, "")) != "":
		e.newLine(strings.Join(args, ""))
	case action == newAction:
		e.newLine(commandLine(args))
	case insert || (action == "" && len(args) == 0):
		return e.browse(ctx)
	default:
		return e.named(ctx, action, args)
	}
	return e.edit(ctx)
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

func (e *editor) named(ctx context.Context, action string, args []string) error {
	if len(args) == 0 {
		name, err := picker.One(ctx, e.pick, picker.Strings(e.book.names()), picker.History("Favorite", nil))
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
	switch action {
	case editAction:
		return e.edit(ctx)
	case removeAction:
		ok, err := process.Confirm(fmt.Sprintf("Remove %q? [y/N] ", e.name))
		if !ok || err != nil {
			return err
		}
		delete(e.book.Favorites, e.name)
		return e.book.write()
	default:
		return e.finish(ctx, runKey, false)
	}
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
	const hint = "Enter: run favorite / edit history   Ctrl-E: edit   Ctrl-S: save"
	i, key, err := e.menu(ctx, "Snippets", hint, rows, editKey, saveKey)
	if err != nil {
		return err
	}
	switch {
	case i < len(names):
		action := editAction
		if key == "" {
			action = ""
		}
		return e.named(ctx, action, names[i:i+1])
	case i > len(names):
		e.item.Line = commands[i-len(names)-1]
		if key == "ctrl-s" {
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
		return fmt.Errorf("favorite %q already exists, use my s edit", name)
	}
	if len(fields) > 0 {
		e.book.rules(e.item.Line).Template = e.item.Line
	}
	e.book.Favorites[name] = e.item.saved(fields)
	return e.book.write()
}
