package main

import (
	"context"
	"errors"
	"fmt"
	"os"
	"slices"
	"strings"

	"github.com/spf13/cobra"
)

const (
	newSnippet    = "new"
	editSnippet   = "edit"
	removeSnippet = "rm"
)

func snippetCommand() *cobra.Command {
	var insert bool
	cmd := withReadline(&cobra.Command{
		Use:     "snippet [name]",
		Aliases: []string{"s"},
		Short:   "Build a command, search Bash history or run a local favorite",
		Long: `Pick a favorite to run it, or press Ctrl-E to change just this run.
Enter on a history entry opens it for editing. Ctrl-S explicitly saves changes.
Use my_readline snippet in a Bash binding to start from the current input line.
With my init bash, new offers the shell's completions as you build a command.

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
From a Readline binding, Tab inserts it for review.

Use only trusted commands and sources. These run as Bash code in a child
shell in the current directory and environment. Use executable names in
place of interactive aliases. Your current cloud target applies at run time.
Favorites, rules and recent choices live in ~/.config/my/snippets.json.
Avoid saving secrets. No sync or account is required.`,
		Example: "  my s new gcp\n  my s new kubectl logs\n  my s edit deploy\n  my s deploy",
		Args:    cobra.MaximumNArgs(1),
		RunE: func(cmd *cobra.Command, args []string) error {
			return startSnippet(cmd.Context(), "", args, insert)
		},
	}, &insert)
	for _, action := range []struct{ use, help string }{
		{"new [command [args...]]", "Build a command using completions, a saved template or free input"},
		{"edit [name]", "Edit a favorite for one run or save the changes"},
		{"rm [name]", "Confirm and remove a favorite, keeping shared sources"},
	} {
		sub := &cobra.Command{
			Use:   action.use,
			Short: action.help,
			Args:  cobra.MaximumNArgs(1),
			RunE: func(cmd *cobra.Command, args []string) error {
				return startSnippet(cmd.Context(), cmd.Name(), args, false)
			},
		}
		if sub.Name() == newSnippet {
			sub.Args = cobra.ArbitraryArgs
			sub.Flags().SetInterspersed(false)
		}
		cmd.AddCommand(sub)
	}
	return cmd
}

type snippetEditor struct {
	book   *snippetBook
	item   snippet
	name   string
	insert bool
	cursor *int
}

func startSnippet(ctx context.Context, action string, args []string, insert bool) error {
	book, err := readSnippets()
	if err != nil {
		return err
	}
	e := &snippetEditor{}
	e.book, e.insert = book, insert
	e.item.Values = make(map[string]string)
	switch {
	case insert && strings.TrimSpace(strings.Join(args, "")) != "":
		e.newLine(strings.Join(args, ""))
		if e.item.Line == strings.Join(args, "") {
			e.cursor = new(len(args[0]))
		}
	case action == newSnippet:
		e.newLine(snippetLine(args))
	case insert || (action == "" && len(args) == 0):
		return e.browse(ctx)
	default:
		return e.named(ctx, action, args)
	}
	return e.edit(ctx)
}

func snippetLine(args []string) string {
	var line strings.Builder
	for i, arg := range args {
		if i > 0 {
			line.WriteString(" ")
		}
		from := 0
		for _, slot := range snippetLiteralSlots(arg, 0, len(arg), false) {
			if from < slot.start {
				line.WriteString(snippetWord(arg[from:slot.start]))
			}
			line.WriteString(arg[slot.start:slot.end])
			from = slot.end
		}
		if from < len(arg) || arg == "" {
			line.WriteString(snippetWord(arg[from:]))
		}
	}
	return line.String()
}

func snippetWord(arg string) string {
	if arg == "" || pathSpecials.MatchString(strings.ReplaceAll(arg, "=", "")) {
		return shellQuote(arg)
	}
	return arg
}

func (e *snippetEditor) newLine(line string) {
	e.item.Line = line
	e.cursor = nil
	if r := e.book.Commands[strings.TrimSpace(line)]; line != "" && r != nil && r.Template != "" {
		e.item.Line = r.Template
	}
}

func (e *snippetEditor) named(ctx context.Context, action string, args []string) error {
	if len(args) == 0 {
		names, err := pick(ctx, e.book.names(), "Favorite", nil, "--no-multi")
		if err != nil {
			return err
		}
		args = names
	}
	e.name = args[0]
	item, err := e.book.favorite(e.name)
	if err != nil {
		return err
	}
	e.item = item
	switch action {
	case editSnippet:
		return e.edit(ctx)
	case removeSnippet:
		ok, err := confirm(fmt.Sprintf("Remove %q? [y/N] ", e.name))
		if !ok || err != nil {
			return err
		}
		delete(e.book.Favorites, e.name)
		return e.book.write()
	default:
		return e.finish(ctx, snippetRun, false)
	}
}

func snippetHistory() ([]string, error) {
	if hasSnippetShell() {
		return snippetShellHistory()
	}
	if !regularFile(os.Getenv("HISTFILE")) {
		return nil, nil
	}
	h, err := bashCommands.read(false)
	return h.keys(), err
}

func (e *snippetEditor) browse(ctx context.Context) error {
	history, err := snippetHistory()
	if err != nil {
		return err
	}
	names := e.book.names()
	rows := make([]string, 0, len(names)+len(history)+1)
	for _, name := range names {
		rows = append(rows, "★ "+name+"    "+e.book.Favorites[name].Line)
	}
	rows = append(rows, "+ New command")
	for _, line := range history {
		rows = append(rows, "History   "+line)
	}
	const hint = "Enter: run favorite / edit history   Ctrl-E: edit   Ctrl-S: save"
	i, key, err := snippetMenu(ctx, "Snippets", hint, rows, "ctrl-e,ctrl-s")
	if err != nil {
		return err
	}
	switch {
	case i < len(names):
		action := editSnippet
		if key == "" {
			action = ""
		}
		return e.named(ctx, action, names[i:i+1])
	case i > len(names):
		e.item.Line = history[i-len(names)-1]
		if key == "ctrl-s" {
			return e.finish(ctx, snippetSave, true)
		}
	}
	return e.edit(ctx)
}

func (e *snippetEditor) save(ctx context.Context, fields []snippetField) error {
	name, err := snippetInput(ctx, "Favorite name", e.name, nil)
	if err != nil {
		return err
	}
	name = strings.TrimSpace(name)
	reserved := []string{newSnippet, editSnippet, removeSnippet, "help"}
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
