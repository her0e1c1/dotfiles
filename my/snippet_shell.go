package main

import (
	"bufio"
	"errors"
	"io"
	"os"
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

func snippetShellHistory() ([]string, error) {
	if !hasSnippetShell() {
		return nil, nil
	}
	reader, err := snippetRequest(nil)
	if err != nil {
		return nil, err
	}
	history, err := reader.ReadString(0)
	if err != nil {
		return nil, err
	}
	lines := liveCommands(strings.TrimSuffix(history, "\x00"))
	if lines == nil {
		return []string{}, nil
	}
	return lines, nil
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
		choices = append(choices, strings.TrimRight(strings.TrimSuffix(choice, "\x00"), " "))
	}
}
