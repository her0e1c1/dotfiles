package snippet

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

	"github.com/her0e1c1/dotfiles/my/internal/lines"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
)

const (
	requestFD = 5
	replyFD   = 6
)

func PrepareShell() {
	if hasShell() {
		syscall.CloseOnExec(requestFD)
		syscall.CloseOnExec(replyFD)
	}
}

func hasShell() bool {
	return shell.Enabled() && os.Getenv("__my_snippet_shell") == "1"
}

type replyReader struct{}

func (replyReader) Read(p []byte) (int, error) {
	n, err := syscall.Read(replyFD, p)
	if err != nil {
		return 0, err
	}
	if n == 0 {
		return 0, io.EOF
	}
	return n, nil
}

func sendRequest(words []string) (*bufio.Reader, error) {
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
		n, err := syscall.Write(requestFD, data)
		if err != nil {
			return nil, err
		}
		data = data[n:]
	}
	return bufio.NewReader(replyReader{}), nil
}

var historyPrefix = regexp.MustCompile(`^ *\d+[ *] `)

func shellHistory() ([]string, error) {
	reader, err := sendRequest(nil)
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
	commands := historyEntries(strings.TrimSuffix(history, "\x00"), marked)
	slices.Reverse(commands)
	return lines.Unique(commands), nil
}

func historyEntries(history, marked string) []string {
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
			line = strings.TrimPrefix(line, historyPrefix.FindString(line))
		}
		entry.WriteString(line)
	}
	return append(entries, strings.TrimSuffix(entry.String(), "\n"))
}

func completionsFor(words []string) ([]string, error) {
	if !hasShell() || len(words) == 0 {
		return nil, nil
	}
	reader, err := sendRequest(words)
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
		choices = append(choices, completionText(strings.TrimSuffix(choice, "\x00")))
	}
}

var completionEscape = regexp.MustCompile(`\\([` + regexp.QuoteMeta(" \t!\"#$&'()*,;<>?[\\]^`{|}~") + `])`)

func completionText(choice string) string {
	return completionEscape.ReplaceAllString(strings.TrimRight(choice, " "), "$1")
}
