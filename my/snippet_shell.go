package main

import (
	"bufio"
	"errors"
	"io"
	"os"
	"regexp"
	"slices"
	"strconv"
	"strings"
	"syscall"
)

const (
	snippetRequestFD = 5
	snippetReplyFD   = 6
)

func hasSnippetShell() bool {
	return shell != nil && os.Getenv("__my_snippet_shell") == "1"
}

type snippetReader struct{}

func (snippetReader) Read(p []byte) (int, error) {
	n, err := syscall.Read(snippetReplyFD, p)
	if err != nil {
		return 0, err
	}
	if n == 0 {
		return 0, io.EOF
	}
	return n, nil
}

func snippetRequest(words []string) (*bufio.Reader, error) {
	var request strings.Builder
	request.WriteString(strconv.Itoa(len(words)) + "\x00")
	for _, word := range words {
		if strings.IndexByte(word, 0) >= 0 {
			return nil, errors.New("completion word contains a NUL byte")
		}
		request.WriteString(word + "\x00")
	}
	data := []byte(request.String())
	for len(data) != 0 {
		n, err := syscall.Write(snippetRequestFD, data)
		if err != nil {
			return nil, err
		}
		data = data[n:]
	}
	return bufio.NewReader(snippetReader{}), nil
}

var snippetHistoryPrefix = regexp.MustCompile(`^ *\d+[ *] `)

func snippetShellHistory() ([]string, error) {
	reader, err := snippetRequest(nil)
	if err != nil {
		return nil, err
	}
	history, err := reader.ReadString(0)
	if err != nil {
		return nil, err
	}
	marked, err := reader.ReadString(0)
	if err != nil {
		return nil, err
	}
	commands := snippetHistoryEntries(strings.TrimSuffix(history, "\x00"), marked)
	slices.Reverse(commands)
	return unique(commands), nil
}

func snippetHistoryEntries(history, marked string) []string {
	var entries []string
	var entry strings.Builder
	for line := range strings.Lines(history) {
		stamped, rest, _ := strings.Cut(marked, "\n")
		marked = rest
		if stamped != strings.TrimSuffix(line, "\n") {
			if entry.Len() != 0 {
				entries = append(entries, strings.TrimSuffix(entry.String(), "\n"))
			}
			entry.Reset()
			line = strings.TrimPrefix(line, snippetHistoryPrefix.FindString(line))
		}
		entry.WriteString(line)
	}
	return append(entries, strings.TrimSuffix(entry.String(), "\n"))
}

func snippetCompletions(words []string) ([]string, error) {
	if !hasSnippetShell() || len(words) == 0 {
		return nil, nil
	}
	reader, err := snippetRequest(words)
	if err != nil {
		return nil, err
	}
	var choices []string
	for {
		choice, err := reader.ReadString(0)
		if err != nil {
			return nil, err
		}
		if choice == "\x00" {
			return choices, nil
		}
		choices = append(choices, snippetCompletionText(strings.TrimSuffix(choice, "\x00")))
	}
}

var snippetCompletionEscape = regexp.MustCompile(`\\([` + regexp.QuoteMeta(" \t!\"#$&'()*,;<>?[\\]^`{|}~") + `])`)

func snippetCompletionText(choice string) string {
	return snippetCompletionEscape.ReplaceAllString(strings.TrimRight(choice, " "), "$1")
}
