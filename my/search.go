package main

import (
	"fmt"
	"os"
	"slices"
	"strings"
	"unicode/utf8"

	"golang.org/x/term"
	"golang.org/x/text/cases"
)

func listTerms(kind string, words []string) ([]string, bool, error) {
	if len(words) > 0 && words[0] == "--" {
		return words[1:], false, nil
	}
	if len(words) == 0 || words[len(words)-1] != "--delete" {
		return words, false, nil
	}
	switch kind {
	case "bh":
		return nil, false, usage("Branch history is read-only.")
	case "rh":
		return nil, false, usage("Repository history is read-only. Use my dh to manage visits.")
	}
	terms := words[:len(words)-1]
	if !slices.ContainsFunc(terms, func(word string) bool { return strings.TrimSpace(word) != "" }) {
		return nil, false, usage("Usage: my " + kind + " list <term> [term ...] --delete")
	}
	return terms, true, nil
}

// Full Unicode folding matches "Straße" with "STRASSE" while keeping the
// original bytes for output and exact deletion.
var fold = cases.Fold()

func listHistory(commands, words []string, current string) ([]string, error) {
	var terms, matches []string
	for _, word := range words {
		// A stray continuation byte could otherwise match part of a valid character.
		if !utf8.ValidString(word) {
			return nil, usage("History search terms must be valid UTF-8.")
		}
		if word != "" {
			terms = append(terms, fold.String(word))
		}
	}
	color := ""
	if len(terms) > 0 && term.IsTerminal(int(os.Stdout.Fd())) && os.Getenv("NO_COLOR") == "" && os.Getenv("TERM") != "dumb" {
		settings, err := loadSettings()
		if err != nil {
			return nil, err
		}
		color = settings.HighlightColor
	}
	for _, command := range commands {
		line := command
		if len(terms) > 0 {
			folded := fold.String(command)
			if slices.ContainsFunc(terms, func(term string) bool { return !strings.Contains(folded, term) }) {
				continue
			}
			if color != "" {
				line = highlight(command, folded, terms, color)
			}
		}
		if command == current {
			line = "* " + line
		}
		// Do not offer to delete entries if the preview could not be written.
		if _, err := fmt.Println(line); err != nil {
			return nil, err
		}
		matches = append(matches, command)
	}
	return matches, nil
}

func highlight(text, folded string, terms []string, color string) string {
	// Mark overlapping hits in the folded string, then copy the matching
	// original characters. A single character may fold to multiple bytes.
	hits := make([]bool, len(folded))
	for _, term := range terms {
		for start := 0; start < len(folded); {
			i := strings.Index(folded[start:], term)
			if i < 0 {
				break
			}
			i += start
			for j := i; j < i+len(term); j++ {
				hits[j] = true
			}
			start = i + 1
		}
	}
	var out strings.Builder
	active := false
	offset := 0
	for len(text) > 0 {
		_, size := utf8.DecodeRuneInString(text)
		char := text[:size]
		end := offset + size
		if size > 1 {
			end = offset + len(fold.String(char))
		}
		matched := slices.Contains(hits[offset:end], true)
		if matched != active {
			if matched {
				out.WriteString("\033[" + color + "m")
			} else {
				out.WriteString("\033[0m")
			}
			active = matched
		}
		out.WriteString(char)
		text = text[size:]
		offset = end
	}
	if active {
		out.WriteString("\033[0m")
	}
	return out.String()
}
