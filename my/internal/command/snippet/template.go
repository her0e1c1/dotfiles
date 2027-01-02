package snippet

import (
	"errors"
	"fmt"
	"regexp"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"mvdan.cc/sh/v3/syntax"
)

type slot struct {
	name         string
	start, end   int
	doubleQuoted bool
}

func references(line string) ([]string, error) {
	slots, err := parseSlots(line)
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

func render(line string, values map[string]string) (string, error) {
	slots, err := parseSlots(line)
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
		word := shell.Quote(value)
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

func parseSlots(line string) ([]slot, error) {
	if strings.IndexByte(line, 0) >= 0 {
		return nil, errors.New("snippet contains a NUL byte")
	}
	file, err := syntax.NewParser().Parse(strings.NewReader(line), "snippet")
	if err != nil {
		return nil, err
	}
	var slots []slot
	syntax.Walk(file, func(node syntax.Node) bool {
		switch n := node.(type) {
		case *syntax.File, *syntax.Stmt, *syntax.BinaryCmd, *syntax.Subshell, *syntax.Block:
			return true
		case *syntax.CallExpr:
			for _, arg := range callWords(n) {
				slots = append(slots, wordSlots(line, arg.Parts, false)...)
			}
		}
		return false
	})
	return slots, nil
}

func callWords(call *syntax.CallExpr) []*syntax.Word {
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

var placeholder = regexp.MustCompile(`\{[a-zA-Z_][a-zA-Z0-9_-]*\}`)

func wordSlots(line string, parts []syntax.WordPart, quoted bool) []slot {
	var slots []slot
	for _, part := range parts {
		switch p := part.(type) {
		case *syntax.DblQuoted:
			slots = append(slots, wordSlots(line, p.Parts, true)...)
		case *syntax.Lit:
			slots = append(slots, literalSlots(line, int(p.Pos().Offset()), int(p.End().Offset()), quoted)...)
		}
	}
	return slots
}

func literalSlots(line string, offset, limit int, quoted bool) []slot {
	var slots []slot
	for _, match := range placeholder.FindAllStringIndex(line[offset:limit], -1) {
		start, end := offset+match[0], offset+match[1]
		prefix := line[:start]
		if strings.HasSuffix(prefix, "$") || (len(prefix)-len(strings.TrimRight(prefix, `\`)))%2 != 0 {
			continue
		}
		slots = append(slots, slot{
			name: line[start+1 : end-1], start: start, end: end, doubleQuoted: quoted,
		})
	}
	return slots
}
