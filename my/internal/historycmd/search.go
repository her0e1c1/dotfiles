package historycmd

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

func historyQuery(words []string) ([]string, bool) {
	var terms []string
	for _, word := range words {
		if word != "" {
			terms = append(terms, historySearchKey(word))
		}
	}
	color := len(terms) > 0 && term.IsTerminal(int(os.Stdout.Fd())) &&
		os.Getenv("NO_COLOR") == "" && os.Getenv("TERM") != "dumb"
	return terms, color
}

func filter(entries, words []string) []string {
	terms, _ := historyQuery(words)
	var matches []string
	for _, entry := range entries {
		if _, matched := matchHistory(entry, terms, false); matched {
			matches = append(matches, entry)
		}
	}
	return matches
}

func listHistory(entries, words []string, current string) ([]string, error) {
	terms, color := historyQuery(words)
	matches := filter(entries, words)
	for _, entry := range matches {
		line, _ := matchHistory(entry, terms, color)
		if entry == current {
			line = "* " + line
		}
		if _, err := fmt.Println(line); err != nil {
			return nil, err
		}
	}
	return matches, nil
}

func matchHistory(command string, terms []string, color bool) (string, bool) {
	if len(terms) == 0 {
		return command, true
	}
	folded := historySearchKey(command)
	for _, term := range terms {
		if !strings.Contains(folded, term) {
			return "", false
		}
	}
	if !color {
		return command, true
	}
	return highlight(command, folded, terms), true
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

func highlight(text, folded string, terms []string) string {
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
				out.WriteString("\033[1;33m")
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
