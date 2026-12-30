package main

import (
	"context"
	"errors"
	"fmt"
	"slices"
	"strings"

	"mvdan.cc/sh/v3/syntax"
)

type snippetField struct {
	name, source, command string
	parents               []string
	picker                bool
}

func (f *snippetField) dynamic() bool {
	return f.command != "" && !f.picker
}

func parseSource(name, source string) (snippetField, error) {
	f := snippetField{}
	f.name, f.source = name, source
	if !strings.HasPrefix(source, "$(") {
		return f, nil
	}
	if !strings.HasSuffix(source, ")") {
		return f, fmt.Errorf("%s: expected $(command) or $(command | fzf)", name)
	}
	body := strings.TrimSpace(strings.TrimSuffix(strings.TrimPrefix(source, "$("), ")"))
	file, err := syntax.NewParser().Parse(strings.NewReader(body), name)
	if err != nil {
		return f, err
	}
	if len(file.Stmts) == 0 {
		return f, errors.New("empty source command")
	}
	f.command = body
	if pipe, ok := file.Stmts[len(file.Stmts)-1].Cmd.(*syntax.BinaryCmd); ok && pipe.Op == syntax.Pipe &&
		strings.TrimSpace(body[pipe.Y.Pos().Offset():]) == "fzf" {
		f.picker = true
		f.command = strings.TrimSpace(body[:pipe.OpPos.Offset()])
	}
	f.parents, err = snippetReferences(f.command)
	return f, err
}

func snippetFields(line string, sources map[string]string) ([]snippetField, error) {
	names, err := snippetReferences(line)
	if err != nil {
		return nil, err
	}
	plan := snippetPlan{sources: sources, seen: make(map[string]bool), fields: nil}
	return plan.fieldsAfter(names)
}

type snippetPlan struct {
	sources map[string]string
	seen    map[string]bool
	fields  []snippetField
}

func (p *snippetPlan) fieldsAfter(names []string) ([]snippetField, error) {
	for _, name := range names {
		if done, ok := p.seen[name]; ok {
			if !done {
				return nil, fmt.Errorf("circular reference to {%s}", name)
			}
			continue
		}
		p.seen[name] = false
		field, err := parseSource(name, p.sources[name])
		if err != nil {
			return nil, err
		}
		if _, err := p.fieldsAfter(field.parents); err != nil {
			return nil, err
		}
		p.seen[name] = true
		p.fields = append(p.fields, field)
	}
	return p.fields, nil
}

func (s *snippet) change(fields []snippetField, name, value string) {
	if old, ok := s.Values[name]; ok && old == value {
		return
	}
	s.Values[name] = value
	changed := map[string]bool{name: true}
	for _, field := range fields {
		if slices.ContainsFunc(field.parents, func(parent string) bool { return changed[parent] }) {
			changed[field.name] = true
			delete(s.Values, field.name)
		}
	}
}

func (f *snippetField) fetch(ctx context.Context, values map[string]string) (string, error) {
	command, err := renderSnippet(f.command, values)
	if err != nil {
		return "", err
	}
	value, err := output(ctx, "bash", "-o", "pipefail", "-c", command)
	if err != nil {
		return "", fmt.Errorf("%s: %w", f.name, err)
	}
	if strings.ContainsRune(value, 0) {
		return "", fmt.Errorf("%s: command output contains a NUL byte", f.name)
	}
	return value, nil
}

func (f *snippetField) choices(ctx context.Context, values map[string]string) ([]string, error) {
	if !f.picker {
		return strings.Split(f.source, "|"), nil
	}
	rows, err := f.fetch(ctx, values)
	if err != nil {
		return nil, err
	}
	return strings.Split(rows, "\n"), nil
}
