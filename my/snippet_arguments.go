package main

import (
	"regexp"
	"strconv"
	"strings"

	shshell "mvdan.cc/sh/v3/shell"
	"mvdan.cc/sh/v3/syntax"
)

func snippetWords(line string) []string {
	words, err := shshell.Split(line)
	if err != nil {
		return strings.Fields(line)
	}
	return words
}

type snippetArgument struct {
	start, end  int
	name, value string
}

var snippetArgumentName = regexp.MustCompile(`^[a-zA-Z_][a-zA-Z0-9_-]*$`)

func snippetWordBounds(line string, point int) (int, int, bool) {
	file, err := syntax.NewParser().Parse(strings.NewReader(line), "")
	if err != nil {
		return 0, 0, false
	}
	start, end := point, point
	syntax.Walk(file, func(node syntax.Node) bool {
		word, ok := node.(*syntax.Word)
		if !ok {
			return true
		}
		left, right := int(word.Pos().Offset()), int(word.End().Offset())
		if left < point && point <= right {
			start, end = left, right
		}
		return false
	})
	return start, end, true
}

func snippetCompletionPrefix(prefix string) string {
	for _, closeQuote := range []string{"", "'", "\""} {
		words, err := shshell.Split(prefix + closeQuote)
		if err == nil && len(words) == 1 {
			return words[0]
		}
	}
	return prefix
}

func snippetArguments(line string) []snippetArgument {
	file, err := syntax.NewParser().Parse(strings.NewReader(line), "")
	if err != nil || len(file.Stmts) != 1 {
		return nil
	}
	call, ok := file.Stmts[0].Cmd.(*syntax.CallExpr)
	if !ok || len(call.Args) == 0 {
		return nil
	}

	var args []snippetArgument
	var flag string
	for i, word := range call.Args[1:] {
		start := int(word.Pos().Offset())
		raw := line[start:word.End().Offset()]
		name := flag
		flag = ""
		if strings.HasPrefix(raw, "-") {
			key, value, found := strings.Cut(raw, "=")
			name = strings.TrimLeft(key, "-")
			if !found {
				flag = name
				continue
			}
			start += len(key) + 1
			raw = value
		}
		if !snippetArgumentName.MatchString(name) {
			name = "arg" + strconv.Itoa(i+1)
		}
		args = append(args, snippetValues(name, raw, start)...)
	}
	return args
}

func snippetValues(name, raw string, start int) []snippetArgument {
	if strings.ContainsAny(raw, "$`<>") {
		return nil
	}
	if strings.ContainsAny(raw, "'\"\\") {
		return snippetValue(name, raw, start)
	}
	if strings.ContainsAny(raw, "*?[") || strings.HasPrefix(raw, "~") {
		return nil
	}
	var args []snippetArgument
	offset := start
	for pair := range strings.SplitSeq(raw, ",") {
		key, value, ok := strings.Cut(pair, "=")
		if !ok || !snippetArgumentName.MatchString(key) {
			return snippetValue(name, raw, start)
		}
		args = append(args, snippetValue(key, value, offset+len(key)+1)...)
		offset += len(pair) + 1
	}
	return args
}

func snippetValue(name, raw string, start int) []snippetArgument {
	values, err := shshell.Split(raw)
	if err != nil || len(values) != 1 || strings.ContainsAny(values[0], "{}\x00") {
		return nil
	}
	return []snippetArgument{{start, start + len(raw), name, values[0]}}
}
