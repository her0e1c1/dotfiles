package snippet

import (
	"context"
	"errors"
	"slices"

	"github.com/her0e1c1/dotfiles/my/internal/lines"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
)

func (e *editor) menu(ctx context.Context, prompt, hint string, rows []string, keys ...string) (int, string, error) {
	m := picker.Records(prompt)
	m.Keys, m.Header = keys, hint
	selected, key, err := picker.Choose(ctx, e.pick, picker.Indexed(rows), m, false)
	if err != nil {
		return -1, "", err
	}
	return selected[0], key, nil
}

func (e *editor) input(ctx context.Context, prompt, text string, refs []string) (string, error) {
	hint := "Enter: accept   Esc: cancel"
	if len(refs) > 0 {
		hint += "   Ctrl-V: append a field reference"
	}
	for {
		value, insert, err := e.pick.Input(ctx, prompt, text, hint)
		if err != nil {
			return "", err
		}
		if !insert {
			return value, nil
		}
		text = value
		if len(refs) > 0 {
			ref, err := picker.One(ctx, e.pick, picker.Strings(refs), picker.Plain("Insert field"))
			if err != nil {
				return "", err
			}
			text += "{" + ref + "}"
		}
	}
}

func (e *editor) choose(ctx context.Context, fields []fieldSpec, field *fieldSpec) error {
	if field.dynamic() {
		value, err := field.fetch(ctx, e.item.Values)
		if err != nil {
			return err
		}
		e.item.Values[field.name] = value
		return nil
	}
	value, err := e.pickValue(ctx, field)
	if err != nil {
		return err
	}
	e.item.change(fields, field.name, value)
	if fingerprint := field.fingerprint(fields, e.item.Values); fingerprint != "" {
		if e.item.Fingerprints == nil {
			e.item.Fingerprints = make(map[string]string)
		}
		e.item.Fingerprints[field.name] = fingerprint
	}
	return nil
}

func (e *editor) pickValue(ctx context.Context, field *fieldSpec) (string, error) {
	values := e.item.Values
	choices, err := field.choices(ctx, values)
	if err != nil {
		return "", err
	}
	recent := e.book.rules(e.item.Line).Recent[field.name]
	rows := field.options(values[field.name], recent, choices)
	if len(rows) > 0 {
		i, _, err := e.menu(ctx, field.name, "", append(rows, "+ Type a value"))
		if err != nil {
			return "", err
		}
		if i < len(rows) {
			return rows[i], nil
		}
	}
	return e.input(ctx, field.name, values[field.name], nil)
}

func (f *fieldSpec) options(current string, recent, choices []string) []string {
	rows := append([]string{current}, recent...)
	if f.picker {
		valid := make(map[string]bool, len(choices))
		for _, choice := range choices {
			valid[choice] = true
		}
		rows = slices.DeleteFunc(rows, func(v string) bool { return !valid[v] })
	}
	return lines.Unique(append(rows, choices...))
}

func (e *editor) fill(
	ctx context.Context, fields []fieldSpec, needed map[string]bool, interactive bool,
) error {
	for _, field := range fields {
		if needed != nil && !needed[field.name] {
			continue
		}
		if e.item.reusable(fields, &field) {
			continue
		}
		if !interactive && !field.dynamic() {
			return errors.New("this favorite needs a value for {" + field.name + "}, use my s edit")
		}
		if err := e.choose(ctx, fields, &field); err != nil {
			return err
		}
	}
	return nil
}

func (s *snippet) reusable(fields []fieldSpec, field *fieldSpec) bool {
	if _, set := s.Values[field.name]; !set || field.dynamic() {
		return false
	}
	if s.Fingerprints[field.name] != field.fingerprint(fields, s.Values) {
		s.invalidate(fields, field.name)
		return false
	}
	return true
}

func (e *editor) editField(ctx context.Context, fields []fieldSpec, i int) error {
	field := fields[i]
	needed := parentsOf(fields[:i+1], func(f fieldSpec) bool { return f.name == field.name })
	if err := e.fill(ctx, fields, needed, true); err != nil {
		return err
	}
	return e.choose(ctx, fields, &field)
}

func (e *editor) source(ctx context.Context, fields []fieldSpec, i int) error {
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
		text, err := e.input(ctx, prompt, source, names)
		if err != nil || text == field.source {
			return err
		}
		source = text
		sources[field.name] = source
		updated, err := planFields(e.item.Line, sources)
		if err != nil {
			sources[field.name] = field.source
			prompt = err.Error()
			continue
		}
		return e.applySource(ctx, updated, field.name)
	}
}

func (e *editor) applySource(ctx context.Context, fields []fieldSpec, name string) error {
	e.item.invalidate(fields, name)
	for i, f := range fields {
		if f.name == name {
			if f.dynamic() {
				return nil
			}
			return e.editField(ctx, fields, i)
		}
	}
	return picker.ErrSelection
}
