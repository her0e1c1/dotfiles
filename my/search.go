package main

import (
	"errors"
	"fmt"
	"os"
	"slices"
	"strings"
	"unicode/utf8"

	"github.com/spf13/cobra"
	"golang.org/x/term"
	"golang.org/x/text/cases"
	"golang.org/x/text/unicode/norm"
)

func validTerms(_ *cobra.Command, terms []string) error {
	if !utf8.ValidString(strings.Join(terms, " ")) {
		return errors.New("search terms must be valid UTF-8")
	}
	return nil
}

var fold = cases.Fold()

func historySearchKey(text string) string {
	return norm.NFC.String(fold.String(norm.NFD.String(text)))
}

func historyQuery(words []string) ([]string, string, error) {
	var terms []string
	for _, word := range words {
		if word != "" {
			terms = append(terms, historySearchKey(word))
		}
	}
	if len(terms) == 0 || !term.IsTerminal(int(os.Stdout.Fd())) ||
		os.Getenv("NO_COLOR") != "" || os.Getenv("TERM") == "dumb" {
		return terms, "", nil
	}
	settings, err := loadSettings()
	return terms, settings.HighlightColor, err
}

func listHistory(commands, words []string, current string) ([]string, error) {
	terms, color, err := historyQuery(words)
	if err != nil {
		return nil, err
	}
	var matches []string
	for _, command := range commands {
		line, matched := matchHistory(command, terms, color)
		if !matched {
			continue
		}
		if command == current {
			line = "* " + line
		}
		if _, err := fmt.Println(line); err != nil {
			return nil, err
		}
		matches = append(matches, command)
	}
	return matches, nil
}

func matchHistory(command string, terms []string, color string) (string, bool) {
	if len(terms) == 0 {
		return command, true
	}
	folded := historySearchKey(command)
	for _, term := range terms {
		if !strings.Contains(folded, term) {
			return "", false
		}
	}
	if color == "" {
		return command, true
	}
	return highlight(command, folded, terms, color), true
}

func matchedBytes(folded string, terms []string) []bool {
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
	return hits
}

func nextFoldedSize(segments *norm.Iter) int {
	start, size := segments.Pos(), 0
	for segments.Pos() == start {
		segment := segments.Next()
		if len(segment) > 1 {
			segment = norm.NFC.Bytes(fold.Bytes(segment))
		}
		size += len(segment)
	}
	return size
}

func highlight(text, folded string, terms []string, color string) string {
	hits := matchedBytes(folded, terms)
	var out strings.Builder
	active := false
	offset := 0
	var segments norm.Iter
	segments.InitString(norm.NFD, text)
	for !segments.Done() {
		start := segments.Pos()
		end := offset + nextFoldedSize(&segments)
		matched := slices.Contains(hits[offset:end], true)
		if matched != active {
			if matched {
				out.WriteString("\033[" + color + "m")
			} else {
				out.WriteString("\033[0m")
			}
			active = matched
		}
		out.WriteString(text[start:segments.Pos()])
		offset = end
	}
	if active {
		out.WriteString("\033[0m")
	}
	return out.String()
}
