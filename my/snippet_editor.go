package main

import (
	"context"
	"errors"
	"fmt"
	"log"
	"os"
	"slices"
	"strings"
)

const (
	snippetRun     = "ctrl-r"
	snippetSave    = "ctrl-s"
	snippetSaveRun = "ctrl-x"
	snippetInsert  = "tab"
	snippetEdit    = "ctrl-e"
	snippetExtract = "ctrl-t"
	snippetSource  = "ctrl-d"
)

func (e *snippetEditor) finish(ctx context.Context, action string, interactive bool) error {
	if strings.TrimSpace(e.item.Line) == "" {
		return errors.New("enter a command")
	}
	fields, err := snippetFields(e.item.Line, e.book.rules(e.item.Line).Sources)
	if err != nil {
		return err
	}
	if action == snippetSave {
		return e.saveOnly(ctx, fields)
	}
	if fillErr := e.fill(ctx, fields, nil, interactive); fillErr != nil {
		return fillErr
	}
	line, err := renderSnippet(e.item.Line, e.item.Values)
	if err != nil {
		return err
	}
	if action == snippetSaveRun {
		if saveErr := e.save(ctx, fields); saveErr != nil {
			return saveErr
		}
	}
	return e.dispatch(ctx, action, line, fields)
}

func (e *snippetEditor) saveOnly(ctx context.Context, fields []snippetField) error {
	needed := snippetParents(fields, func(f snippetField) bool { return f.picker })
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

func (e *snippetEditor) dispatch(ctx context.Context, action, line string, fields []snippetField) error {
	switch action {
	case snippetInsert:
		return shellAction("readline", line, "")
	case copyKey:
		return copyToClipboard(ctx, strings.NewReader(line))
	default:
		return e.run(ctx, line, fields)
	}
}

func (e *snippetEditor) run(ctx context.Context, line string, fields []snippetField) error {
	if err := run(ctx, "bash", "-c", line); err != nil {
		return err
	}
	if err := rememberSnippet(e.item, fields); err != nil {
		log.New(os.Stderr, "", 0).Print("Could not record snippet choices: ", err)
	}
	if e.insert {
		return shellAction("readline", "", "")
	}
	return nil
}

func (e *snippetEditor) edit(ctx context.Context) error {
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

func (e *snippetEditor) step(ctx context.Context) (string, error) {
	line := e.item.Line
	fields, err := snippetFields(line, e.book.rules(line).Sources)
	if err != nil {
		return "", e.editLine(ctx, err.Error())
	}
	rows := snippetRows(fields, e.item.Values)
	completions, err := e.suggestions()
	if err != nil {
		return "", err
	}
	rows = append(rows, completions.words...)
	rows = append(rows, "+ Edit command", "+ Make fields from arguments", "+ Add field")
	keys := []string{snippetEdit, snippetExtract, snippetSource, snippetRun, snippetSave, snippetSaveRun, copyKey}
	hint := line + "\nEnter: choose   Ctrl-E: command   Ctrl-T: make fields   Ctrl-D: add / define field" +
		"\nCtrl-R: run   Ctrl-S: save   Ctrl-X: save & run   Ctrl-Y: copy"
	if e.insert {
		keys = append(keys, snippetInsert)
		hint += "   Tab: insert"
	}
	i, key, err := snippetMenu(ctx, "Snippet", hint, rows, strings.Join(keys, ","))
	if err != nil {
		return "", err
	}
	switch key {
	case snippetEdit:
		return "", e.editLine(ctx, "Command")
	case snippetExtract:
		return "", e.extract(ctx)
	case snippetSource:
		return "", e.source(ctx, fields, i)
	case "":
		return "", e.selectRow(ctx, fields, completions, i)
	default:
		return key, nil
	}
}

type snippetSuggestions struct {
	before, after string
	words         []string
}

func (e *snippetEditor) suggestions() (snippetSuggestions, error) {
	line := e.item.Line
	if e.cursor == nil {
		return snippetInsertion(line, len(line))
	}
	point := *e.cursor
	start, end, ok := snippetWordBounds(line, point)
	if !ok {
		return snippetSuggestions{}, nil
	}
	if start == point {
		return snippetInsertion(line, point)
	}
	prefix := snippetCompletionPrefix(line[start:point])
	matches, err := snippetCompletions(append(snippetWords(line[:start]), prefix))
	if err != nil {
		return snippetSuggestions{}, err
	}
	if len(matches) == 0 || (point == end && slices.Contains(matches, prefix)) {
		return snippetInsertion(line, end)
	}
	return snippetSuggestions{before: line[:start], after: line[end:], words: unique(matches)}, nil
}

func snippetInsertion(line string, point int) (snippetSuggestions, error) {
	before, after := line[:point], line[point:]
	options, err := snippetCompletions(append(snippetWords(before), ""))
	if before != "" && strings.TrimRight(before, " \t\n") == before {
		before += " "
	}
	if after != "" && strings.TrimLeft(after, " \t\n") == after {
		after = " " + after
	}
	return snippetSuggestions{before: before, after: after, words: unique(options)}, err
}

func snippetRows(fields []snippetField, values map[string]string) []string {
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

func (e *snippetEditor) selectRow(ctx context.Context, fields []snippetField, options snippetSuggestions, i int) error {
	if i < len(fields) {
		return e.editField(ctx, fields, i)
	}
	i -= len(fields)
	switch {
	case i < len(options.words):
		before := options.before + snippetWord(options.words[i])
		e.newLine(before + options.after)
		if options.after != "" && e.item.Line == before+options.after {
			e.cursor = new(len(before))
		}
		return nil
	case i == len(options.words):
		return e.editLine(ctx, "Command")
	case i == len(options.words)+1:
		return e.extract(ctx)
	default:
		return e.addField(ctx)
	}
}

func (e *snippetEditor) editLine(ctx context.Context, prompt string) error {
	line, err := snippetInput(ctx, prompt, e.item.Line, nil)
	if err == nil {
		e.item.Line = line
		e.cursor = nil
	}
	return err
}

func (e *snippetEditor) addField(ctx context.Context) error {
	name, err := snippetInput(ctx, "New field name", "", nil)
	if err != nil {
		return err
	}
	if !snippetArgumentName.MatchString(name) {
		return errors.New("use a letter or _ first, then letters, digits, - or _")
	}
	e.cursor = nil
	e.item.Line = strings.TrimSpace(e.item.Line + " {" + name + "}")
	fields, err := snippetFields(e.item.Line, e.book.rules(e.item.Line).Sources)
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

func (e *snippetEditor) extract(ctx context.Context) error {
	args := snippetArguments(e.item.Line)
	if len(args) == 0 {
		return e.editLine(ctx, "Type {field} in an argument")
	}
	rows := make([]string, len(args))
	for i, arg := range args {
		rows[i] = fmt.Sprintf("%d   {%s}   %s", i+1, arg.name, arg.value)
	}
	indices, err := pickIndices(ctx, rows, "Make fields", nil, "--multi", "--header", multiSelectHeader)
	if err != nil {
		return err
	}
	slices.Sort(indices)
	item := snippet{Line: e.item.Line, Values: make(map[string]string), Fingerprints: nil}
	for _, i := range slices.Backward(indices) {
		if inputErr := item.extractArgument(ctx, args[i]); inputErr != nil {
			return inputErr
		}
	}
	fields, err := snippetFields(item.Line, e.book.rules(item.Line).Sources)
	if err != nil {
		return err
	}
	for _, f := range fields {
		if value, ok := item.Values[f.name]; ok {
			e.item.change(fields, f.name, value)
		}
	}
	e.item.Line = item.Line
	e.cursor = nil
	return nil
}

func (s *snippet) extractArgument(ctx context.Context, arg snippetArgument) error {
	name, err := snippetInput(ctx, "Name for "+arg.value, arg.name, nil)
	if err != nil {
		return err
	}
	if !snippetArgumentName.MatchString(name) || strings.Contains(s.Line, "{"+name+"}") {
		return fmt.Errorf("invalid or duplicate field name %q", name)
	}
	s.Values[name] = arg.value
	s.Line = s.Line[:arg.start] + "{" + name + "}" + s.Line[arg.end:]
	return nil
}
