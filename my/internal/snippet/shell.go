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
	shshell "mvdan.cc/sh/v3/shell"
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

func shellOutput(args ...string) (string, error) {
	reader, err := sendRequest(args)
	if err != nil {
		return "", err
	}
	output, err := reader.ReadString(0)
	return strings.TrimSuffix(output, "\x00"), err
}

var historyPrefix = regexp.MustCompile(`^ *\d+[ *] `)

func shellHistory() ([]string, error) {
	history, err := shellOutput("history", "")
	if err != nil {
		return nil, err
	}
	marked, err := shellOutput("history", "+")
	if err != nil {
		return nil, err
	}
	commands := historyEntries(history, marked)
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

func completionsFor(words []string, prefix string) ([]string, error) {
	if !hasShell() {
		return nil, nil
	}
	if len(words) == 0 {
		return compgen("commands", prefix)
	}
	for attempt := 0; ; attempt++ {
		spec, err := shellOutput("spec", words[0])
		if err != nil {
			return nil, err
		}
		switch option, value := completionSpec(spec); option {
		case "-W":
			return compgen("words", value, prefix)
		case "-F":
			choices, reload, err := completeFunction(value, append(words, prefix))
			if !reload || attempt > 0 {
				return choices, err
			}
		default:
			return nil, nil
		}
	}
}

var wordListExpansion = regexp.MustCompile("[$`]|[<>]\\(")

func completionSpec(spec string) (string, string) {
	fields, err := shshell.Split(spec)
	if err != nil {
		return "", ""
	}
	for i := 1; i+1 < len(fields); i++ {
		switch fields[i] {
		case "-A", "-G", "-C", "-P", "-S", "-X", "-o":
			i++
		case "-W":
			if wordListExpansion.MatchString(fields[i+1]) {
				return "", ""
			}
			return "-W", fields[i+1]
		case "-F":
			return "-F", fields[i+1]
		}
	}
	return "", ""
}

func compgen(args ...string) ([]string, error) {
	output, err := shellOutput(args...)
	if err != nil {
		return nil, err
	}
	var choices []string
	for line := range strings.Lines(output) {
		choices = append(choices, completionText(strings.TrimSuffix(line, "\n")))
	}
	return choices, nil
}

func completeFunction(fn string, words []string) ([]string, bool, error) {
	reader, err := sendRequest(append([]string{"function", fn}, words...))
	if err != nil {
		return nil, false, err
	}
	status, err := reader.ReadString(0)
	if err != nil || status == "\x00" {
		return nil, false, err
	}
	var choices []string
	for {
		choice, err := reader.ReadString(0)
		if err != nil {
			return nil, false, err
		}
		if choice == "\x00" {
			return choices, status == "124\x00", nil
		}
		choices = append(choices, completionText(strings.TrimSuffix(choice, "\x00")))
	}
}

var completionEscape = regexp.MustCompile(`\\([` + regexp.QuoteMeta(" \t!\"#$&'()*,;<>?[\\]^`{|}~") + `])`)

func completionText(choice string) string {
	return completionEscape.ReplaceAllString(strings.TrimRight(choice, " "), "$1")
}
