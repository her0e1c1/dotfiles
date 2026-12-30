package main

import (
	"errors"
	"fmt"
	"regexp"
	"slices"
	"strings"

	"mvdan.cc/sh/v3/syntax"
)

type snippetSlot struct {
	name         string
	start, end   int
	doubleQuoted bool
}

func snippetReferences(line string) ([]string, error) {
	slots, err := snippetSlots(line)
	if err != nil {
		return nil, err
	}
	var names []string
	for _, slot := range slots {
		if !slices.Contains(names, slot.name) {
			names = append(names, slot.name)
		}
	}
	return names, nil
}

func renderSnippet(line string, values map[string]string) (string, error) {
	slots, err := snippetSlots(line)
	if err != nil {
		return "", err
	}
	var out strings.Builder
	from := 0
	for _, slot := range slots {
		value, ok := values[slot.name]
		if !ok {
			return "", fmt.Errorf("missing value for {%s}", slot.name)
		}
		if strings.IndexByte(value, 0) >= 0 {
			return "", fmt.Errorf("value for {%s} contains a NUL byte", slot.name)
		}
		word := shellQuote(value)
		if slot.doubleQuoted {
			word = `"` + word + `"`
		}
		out.WriteString(line[from:slot.start])
		out.WriteString(word)
		from = slot.end
	}
	out.WriteString(line[from:])
	return out.String(), nil
}

func snippetSlots(line string) ([]snippetSlot, error) {
	if strings.IndexByte(line, 0) >= 0 {
		return nil, errors.New("snippet contains a NUL byte")
	}
	file, err := syntax.NewParser().Parse(strings.NewReader(line), "snippet")
	if err != nil {
		return nil, err
	}
	var slots []snippetSlot
	syntax.Walk(file, func(node syntax.Node) bool {
		switch n := node.(type) {
		case *syntax.File, *syntax.Stmt, *syntax.BinaryCmd, *syntax.Subshell, *syntax.Block:
			return true
		case *syntax.CallExpr:
			for _, arg := range snippetCallWords(n) {
				slots = append(slots, snippetWordSlots(line, arg.Parts, false)...)
			}
		}
		return false
	})
	return slots, nil
}

func snippetCallWords(call *syntax.CallExpr) []*syntax.Word {
	var words []*syntax.Word
	for _, assignment := range call.Assigns {
		if assignment.Value != nil {
			words = append(words, assignment.Value)
		}
	}
	if len(call.Args) > 1 {
		words = append(words, call.Args[1:]...)
	}
	return words
}

var snippetPlaceholder = regexp.MustCompile(`\{[a-zA-Z_][a-zA-Z0-9_-]*\}`)

func snippetWordSlots(line string, parts []syntax.WordPart, quoted bool) []snippetSlot {
	var slots []snippetSlot
	for _, part := range parts {
		switch p := part.(type) {
		case *syntax.DblQuoted:
			slots = append(slots, snippetWordSlots(line, p.Parts, true)...)
		case *syntax.Lit:
			slots = append(slots, snippetLiteralSlots(line, int(p.Pos().Offset()), int(p.End().Offset()), quoted)...)
		}
	}
	return slots
}

func snippetLiteralSlots(line string, offset, limit int, quoted bool) []snippetSlot {
	var slots []snippetSlot
	for _, match := range snippetPlaceholder.FindAllStringIndex(line[offset:limit], -1) {
		start, end := offset+match[0], offset+match[1]
		prefix := line[:start]
		if strings.HasSuffix(prefix, "$") || (len(prefix)-len(strings.TrimRight(prefix, `\`)))%2 != 0 {
			continue
		}
		slots = append(slots, snippetSlot{
			name: line[start+1 : end-1], start: start, end: end, doubleQuoted: quoted,
		})
	}
	return slots
}
