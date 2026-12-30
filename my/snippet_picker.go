package main

import (
	"context"
	"errors"
	"slices"
	"strings"
)

func snippetMenu(ctx context.Context, prompt, hint string, rows []string, keys string) (int, string, error) {
	args := singlePickArgs(prompt, "--read0", "--print0", "--header", hint, "--expect", keys)
	result, err := fzfOutput(ctx, rows, "\x00", args...)
	if err != nil {
		return -1, "", err
	}
	const keyedItem = 2
	if len(result) != keyedItem || (result[0] != "" && !slices.Contains(strings.Split(keys, ","), result[0])) {
		return -1, "", errSelection
	}
	i := slices.Index(rows, result[1])
	if i < 0 {
		return -1, "", errSelection
	}
	return i, result[0], nil
}

func snippetInput(ctx context.Context, prompt, text string, refs []string) (string, error) {
	hint := "Enter: accept   Esc: cancel"
	if len(refs) > 0 {
		hint += "   Ctrl-V: append a field reference"
	}
	for {
		args := singlePickArgs(prompt, "--disabled", "--read0", "--print0", "--print-query",
			"--expect=ctrl-v", "--query="+text, "--header", hint)
		result, err := fzfOutput(ctx, []string{" "}, "\x00", args...)
		if err != nil {
			return "", err
		}
		const queryKeyAndRow = 3
		if len(result) != queryKeyAndRow {
			return "", errSelection
		}
		text = result[0]
		if result[1] == "" {
			return text, nil
		}
		if len(refs) > 0 {
			ref, err := pickLine(ctx, refs, singlePickArgs("Insert field")...)
			if err != nil {
				return "", err
			}
			text += "{" + ref + "}"
		}
	}
}

func (e *snippetEditor) choose(ctx context.Context, field *snippetField) (string, error) {
	values := e.item.Values
	if field.dynamic() {
		return field.fetch(ctx, values)
	}
	choices, err := field.choices(ctx, values)
	if err != nil {
		return "", err
	}
	recent := e.book.rules(e.item.Line).Recent[field.name]
	rows := field.options(values[field.name], recent, choices)
	if len(rows) > 0 {
		args := singlePickArgs(field.name, "--read0", "--print0")
		indices, err := fzfIndices(ctx, append(rows, "+ Type a value"), "\x00", args...)
		if err != nil {
			return "", err
		}
		if i := indices[0]; i < len(rows) {
			return rows[i], nil
		}
	}
	return snippetInput(ctx, field.name, values[field.name], nil)
}

func (f *snippetField) options(current string, recent, choices []string) []string {
	rows := append([]string{current}, recent...)
	if f.picker {
		valid := make(map[string]bool, len(choices))
		for _, choice := range choices {
			valid[choice] = true
		}
		rows = slices.DeleteFunc(rows, func(v string) bool { return !valid[v] })
	}
	return unique(append(rows, choices...))
}

func (e *snippetEditor) fill(ctx context.Context, fields []snippetField, interactive bool) error {
	for _, field := range fields {
		_, set := e.item.Values[field.name]
		if set && !field.dynamic() {
			continue
		}
		if !interactive && !field.dynamic() {
			return errors.New("this favorite needs a value for {" + field.name + "}, use my s edit")
		}
		value, err := e.choose(ctx, &field)
		if err != nil {
			return err
		}
		e.item.Values[field.name] = value
	}
	return nil
}

func (e *snippetEditor) editField(ctx context.Context, fields []snippetField, i int) error {
	field := fields[i]
	needed := map[string]bool{field.name: true}
	for _, f := range slices.Backward(fields[:i+1]) {
		if needed[f.name] {
			for _, parent := range f.parents {
				needed[parent] = true
			}
		}
	}
	deps := slices.DeleteFunc(slices.Clone(fields[:i]), func(f snippetField) bool { return !needed[f.name] })
	if err := e.fill(ctx, deps, true); err != nil {
		return err
	}
	value, err := e.choose(ctx, &field)
	if err != nil {
		return err
	}
	e.item.change(fields, field.name, value)
	return nil
}

func (e *snippetEditor) source(ctx context.Context, fields []snippetField, i int) error {
	if i >= len(fields) {
		return e.addField(ctx)
	}
	var names []string
	for j, field := range fields {
		if i != j {
			names = append(names, field.name)
		}
	}
	field := fields[i]
	sources := e.book.rules(e.item.Line).Sources
	prompt := field.name + " · A|B, $(cmd), $(cmd | fzf) or blank"
	source := field.source
	for {
		text, err := snippetInput(ctx, prompt, source, names)
		if err != nil || text == field.source {
			return err
		}
		source = text
		sources[field.name] = source
		updated, err := snippetFields(e.item.Line, sources)
		if err != nil {
			sources[field.name] = field.source
			prompt = err.Error()
			continue
		}
		return e.applySource(ctx, updated, field.name)
	}
}

func (e *snippetEditor) applySource(ctx context.Context, fields []snippetField, name string) error {
	delete(e.item.Values, name)
	for i, f := range fields {
		if f.name == name {
			if f.dynamic() {
				return nil
			}
			return e.editField(ctx, fields, i)
		}
	}
	return errSelection
}
