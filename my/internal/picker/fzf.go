package picker

import (
	"context"
	"errors"
	"io"
	"os"
	"os/exec"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/process"
)

const (
	CopyKey           = "ctrl-y"
	previewBinding    = "ctrl-v:toggle-preview"
	MultiSelectHelp   = " (Tab to select multiple)"
	MultiSelectHeader = "Tab: select multiple"
	MarkHeader        = MultiSelectHeader + "   Enter: prompt for confirmation"
)

var ErrSelection = errors.New("Unexpected selection from fzf.")

func output(ctx context.Context, rows []string, separator string, args ...string) ([]string, error) {
	if separator == "\x00" {
		args = append([]string{"--read0", "--print0"}, args...)
	}
	input := strings.Join(rows, separator)
	if separator == "\n" && input != "" {
		input += "\n"
	}
	picker := exec.CommandContext(ctx, "fzf", args...)
	picker.Stdin = strings.NewReader(input)
	picker.Stderr = os.Stderr
	out, err := picker.Output()
	if err != nil {
		return nil, err
	}
	if len(out) == 0 {
		return nil, process.ErrFailed
	}
	return strings.Split(strings.TrimSuffix(string(out), separator), separator), nil
}

func selectionIndices(rows, selected []string) ([]int, error) {
	switch len(selected) {
	case 0:
		return nil, ErrSelection
	case 1:
		i := slices.Index(rows, selected[0])
		if i < 0 {
			return nil, ErrSelection
		}
		return []int{i}, nil
	}
	first := make(map[string]int, len(rows))
	for i, row := range slices.Backward(rows) {
		first[row] = i
	}
	indices := make([]int, len(selected))
	for i, row := range selected {
		index, ok := first[row]
		if !ok {
			return nil, ErrSelection
		}
		indices[i] = index
	}
	return indices, nil
}

func Interrupted(err error) bool {
	exit, ok := errors.AsType[*exec.ExitError](err)
	return ok && exit.ExitCode() == process.InterruptExit
}

func NoMatch(err error) bool {
	exit, ok := errors.AsType[*exec.ExitError](err)
	return ok && exit.ExitCode() == 1
}

func Canceled(err error) bool {
	return Interrupted(err) || NoMatch(err)
}

type FZF struct{}

func New() *FZF { return &FZF{} }

func (*FZF) WalkPaths(ctx context.Context, query string) ([]byte, error) {
	picker := exec.CommandContext(ctx, "fzf", "--walker=file,dir,follow,hidden", "--multi", "--print0",
		"--scheme=path", "--tiebreak=pathname,index", "--keep-right", "--filepath-word",
		"--header", MultiSelectHeader+"   Enter: accept",
		"--prompt", "Path > ", "--query="+query)
	picker.Stdin, picker.Stderr = os.Stdin, os.Stderr
	return picker.Output()
}

func (*FZF) Select(ctx context.Context, req Request) (Selection, error) {
	m, rows := req.Menu, req.Rows
	if len(rows) == 0 {
		if m.mode == history || m.mode == paths {
			return Selection{}, ErrNoHistory
		}
		return Selection{}, ErrEmpty
	}
	sep := "\n"
	if m.mode == history || m.mode == records {
		sep = "\x00"
	}
	result, err := output(ctx, rows, sep, m.args(req.Multi)...)
	if err != nil {
		return Selection{}, err
	}
	indices, key, err := parseSelection(rows, result, m.Keys, req.Multi)
	return Selection{Indices: indices, Key: key}, err
}

func parseSelection(rows, result, keys []string, multi bool) ([]int, string, error) {
	var key string
	if len(keys) > 0 {
		if len(result) == 0 || result[0] != "" && !slices.Contains(keys, result[0]) {
			return nil, "", ErrSelection
		}
		key, result = result[0], result[1:]
	}
	if !multi && len(result) != 1 {
		return nil, "", ErrSelection
	}
	indices, err := selectionIndices(rows, result)
	if err != nil {
		return nil, "", err
	}
	return indices, key, nil
}

func (m *Menu) promptArgs() []string {
	var args []string
	if m.AutoSelect {
		args = append(args, "--select-1")
	}
	if m.ExitOnEmpty {
		args = append(args, "--exit-0")
	}
	args = append(args, "--prompt", m.Prompt+" > ")
	switch m.mode {
	case plain, records:
	case history:
		args = append(args, "--scheme=history", "--query", m.Query)
	case paths:
		args = append(args, "--query", m.Query,
			"--scheme=path", "--tiebreak=pathname,index", "--keep-right", "--filepath-word")
	}
	return args
}

func (m *Menu) args(multi bool) []string {
	args := m.promptArgs()
	if m.FullScreen {
		args = append(args, "--height", "100%")
	}
	if m.KeepOrder {
		args = append(args, "--no-sort")
	}
	if multi {
		args = append(args, "--multi")
	} else {
		args = append(args, "--no-multi")
	}
	if m.Header != "" {
		args = append(args, "--header", m.Header)
	}
	if len(m.Keys) > 0 {
		args = append(args, "--expect", strings.Join(m.Keys, ","))
	}
	return append(args, m.Preview.args()...)
}

func (*FZF) Input(ctx context.Context, prompt, text, hint string) (string, bool, error) {
	result, err := output(ctx, []string{" "}, "\x00", "--no-multi", "--prompt", prompt+" > ",
		"--disabled", "--print-query", "--expect=ctrl-v", "--query="+text, "--header", hint)
	if err != nil {
		return "", false, err
	}
	const fields = 3
	if len(result) != fields || (result[1] != "" && result[1] != "ctrl-v") {
		return "", false, ErrSelection
	}
	return result[0], result[1] == "ctrl-v", nil
}

func (*FZF) Grep(ctx context.Context, matches io.Reader) (string, error) {
	cmd := exec.CommandContext(ctx, "fzf", "--exit-0", "--delimiter", `\x00`, "--with-nth", "{1}:{2}",
		"--prompt", "Grep > ")
	cmd.Stdin, cmd.Stderr = matches, os.Stderr
	out, err := cmd.Output()
	return string(out), err
}

func (*FZF) Links(ctx context.Context, rows []string, query, action string) ([]string, string, error) {
	result, err := output(ctx, rows, "\x00", "--multi", "--prompt", "URL > ",
		"--scheme=history", "--query", query, "--delimiter", `\t`,
		"--with-nth=1,2", "--accept-nth=2", "--expect", CopyKey,
		"--header", MultiSelectHeader+"   "+action+"   Ctrl-Y: copy   Ctrl-P: preview",
		"--with-shell", "sh -c", "--preview", `printf '%s\n' {3}`, "--preview-window", "down,40%,wrap",
		"--bind", "ctrl-p:toggle-preview")
	if err != nil {
		return nil, "", err
	}
	if len(result) <= 1 || result[0] != "" && result[0] != CopyKey {
		return nil, "", ErrSelection
	}
	return result[1:], result[0], nil
}
