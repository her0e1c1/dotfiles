package snippet

import (
	"context"
	"errors"
	"fmt"
	"log"
	"os"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
)

const (
	runKey     = "ctrl-r"
	saveKey    = "ctrl-s"
	saveRunKey = "ctrl-x"
	insertKey  = "tab"
	editKey    = "ctrl-e"
	extractKey = "ctrl-t"
	sourceKey  = "ctrl-d"
)

func (e *editor) finish(ctx context.Context, action string, interactive bool) error {
	if strings.TrimSpace(e.item.Line) == "" {
		return errors.New("enter a command")
	}
	fields, err := planFields(e.item.Line, e.book.rules(e.item.Line).Sources)
	if err != nil {
		return err
	}
	if action == saveKey {
		return e.saveOnly(ctx, fields)
	}
	if fillErr := e.fill(ctx, fields, nil, interactive); fillErr != nil {
		return fillErr
	}
	line, err := render(e.item.Line, e.item.Values)
	if err != nil {
		return err
	}
	if action == saveRunKey {
		if saveErr := e.save(ctx, fields); saveErr != nil {
			return saveErr
		}
	}
	return e.dispatch(ctx, action, line, fields)
}

func (e *editor) saveOnly(ctx context.Context, fields []fieldSpec) error {
	needed := parentsOf(fields, func(f fieldSpec) bool { return f.picker })
	for _, f := range fields {
		if !f.dynamic() {
			needed[f.name] = true
		}
	}
	if err := e.fill(ctx, fields, needed, true); err != nil {
		return err
	}
	return e.save(ctx, fields)
}

func (e *editor) dispatch(ctx context.Context, action, line string, fields []fieldSpec) error {
	switch action {
	case insertKey:
		return shell.SetReadline(line, "")
	case picker.CopyKey:
		return shell.Copy(ctx, strings.NewReader(line))
	default:
		return e.run(ctx, line, fields)
	}
}

func (e *editor) run(ctx context.Context, line string, fields []fieldSpec) error {
	if err := process.Run(ctx, "bash", "-c", line); err != nil {
		return err
	}
	if err := remember(e.item, fields); err != nil {
		log.New(os.Stderr, "", 0).Print("Could not record snippet choices: ", err)
	}
	if e.insert {
		return shell.SetReadline("", "")
	}
	return nil
}

func (e *editor) edit(ctx context.Context) error {
	for {
		action, err := e.step(ctx)
		if err != nil {
			return err
		}
		if action != "" {
			return e.finish(ctx, action, true)
		}
	}
}

func (e *editor) step(ctx context.Context) (string, error) {
	line := e.item.Line
	fields, err := planFields(line, e.book.rules(line).Sources)
	if err != nil {
		return "", e.editLine(ctx, err.Error())
	}
	rows := fieldRows(fields, e.item.Values)
	rows = append(rows, "+ Edit command", "+ Make fields from arguments", "+ Add field")
	keys := []string{editKey, extractKey, sourceKey, runKey, saveKey, saveRunKey, picker.CopyKey}
	hint := line + "\nEnter: choose   Ctrl-E: command   Ctrl-T: make fields   Ctrl-D: add / define field" +
		"\nCtrl-R: run   Ctrl-S: save   Ctrl-X: save & run   Ctrl-Y: copy"
	if e.insert {
		keys = append(keys, insertKey)
		hint += "   Tab: insert"
	}
	i, key, err := e.menu(ctx, "Snippet", hint, rows, keys...)
	if err != nil {
		return "", err
	}
	switch key {
	case editKey:
		return "", e.editLine(ctx, "Command")
	case extractKey:
		return "", e.extract(ctx)
	case sourceKey:
		return "", e.source(ctx, fields, i)
	case "":
		return "", e.selectRow(ctx, fields, i)
	default:
		return key, nil
	}
}

func fieldRows(fields []fieldSpec, values map[string]string) []string {
	rows := make([]string, len(fields))
	for i, f := range fields {
		value, ok := values[f.name]
		if !ok {
			value = "…"
		}
		rows[i] = fmt.Sprintf("{%s}    %s    %s", f.name, value, f.source)
	}
	return rows
}

func (e *editor) selectRow(ctx context.Context, fields []fieldSpec, i int) error {
	if i < len(fields) {
		return e.editField(ctx, fields, i)
	}
	switch i - len(fields) {
	case 0:
		return e.editLine(ctx, "Command")
	case 1:
		return e.extract(ctx)
	default:
		return e.addField(ctx)
	}
}

func (e *editor) editLine(ctx context.Context, prompt string) error {
	line, err := e.input(ctx, prompt, e.item.Line, nil)
	if err == nil {
		e.item.Line = line
	}
	return err
}

func (e *editor) addField(ctx context.Context) error {
	name, err := e.input(ctx, "New field name", "", nil)
	if err != nil {
		return err
	}
	if !argumentName.MatchString(name) {
		return errors.New("use a letter or _ first, then letters, digits, - or _")
	}
	e.item.Line = strings.TrimSpace(e.item.Line + " {" + name + "}")
	fields, err := planFields(e.item.Line, e.book.rules(e.item.Line).Sources)
	if err != nil {
		return err
	}
	for i, f := range fields {
		if f.name == name {
			return e.source(ctx, fields, i)
		}
	}
	return errors.New("add a command before adding a field")
}

func (e *editor) extract(ctx context.Context) error {
	args := arguments(e.item.Line)
	if len(args) == 0 {
		return e.editLine(ctx, "Type {field} in an argument")
	}
	rows := make([]string, len(args))
	for i, arg := range args {
		rows[i] = fmt.Sprintf("%d   {%s}   %s", i+1, arg.name, arg.value)
	}
	m := picker.History("Make fields", nil)
	m.Header = picker.MultiSelectHeader
	indices, err := picker.Many(ctx, e.pick, picker.Indexed(rows), m)
	if err != nil {
		return err
	}
	slices.Sort(indices)
	item := snippet{Line: e.item.Line, Values: make(map[string]string), Fingerprints: nil}
	for _, i := range slices.Backward(indices) {
		if inputErr := e.extractArgument(ctx, &item, args[i]); inputErr != nil {
			return inputErr
		}
	}
	fields, err := planFields(item.Line, e.book.rules(item.Line).Sources)
	if err != nil {
		return err
	}
	for _, f := range fields {
		if value, ok := item.Values[f.name]; ok {
			e.item.change(fields, f.name, value)
		}
	}
	e.item.Line = item.Line
	return nil
}

func (e *editor) extractArgument(ctx context.Context, s *snippet, arg argument) error {
	name, err := e.input(ctx, "Name for "+arg.value, arg.name, nil)
	if err != nil {
		return err
	}
	if !argumentName.MatchString(name) || strings.Contains(s.Line, "{"+name+"}") {
		return fmt.Errorf("invalid or duplicate field name %q", name)
	}
	s.Values[name] = arg.value
	s.Line = s.Line[:arg.start] + "{" + name + "}" + s.Line[arg.end:]
	return nil
}
