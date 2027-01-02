package fzf

import (
	"context"
	"errors"
	"io"
	"os"
	"os/exec"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
	"golang.org/x/term"
)

const (
	CopyKey         = "ctrl-y"
	previewKey      = "ctrl-v"
	MultiSelectHelp = " (Tab to select multiple)"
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
		return nil, exitError(err)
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

const noMatchExit = 1

func exitError(err error) error {
	exit, ok := errors.AsType[*exec.ExitError](err)
	if ok && (exit.ExitCode() == noMatchExit || exit.ExitCode() == process.InterruptExit) {
		return process.CanceledError(exit.ExitCode())
	}
	return err
}

func Interrupted(err error) bool {
	status, ok := errors.AsType[process.CanceledError](err)
	return ok && int(status) == process.InterruptExit
}

func NoMatch(err error) bool {
	status, ok := errors.AsType[process.CanceledError](err)
	return ok && int(status) == noMatchExit
}

func Canceled(err error) bool {
	return Interrupted(err) || NoMatch(err)
}

type fzf struct{}

func (p *fzf) One(ctx context.Context, rows []string, menu *Menu) (string, error) {
	index, err := p.Index(ctx, rows, menu)
	if err != nil {
		return "", err
	}
	return rows[index], nil
}

func (p *fzf) Many(ctx context.Context, rows []string, menu *Menu) ([]string, error) {
	indices, err := p.Indices(ctx, rows, menu)
	if err != nil {
		return nil, err
	}
	selected := make([]string, len(indices))
	for i, index := range indices {
		selected[i] = rows[index]
	}
	return selected, nil
}

func (*fzf) Index(ctx context.Context, rows []string, menu *Menu) (int, error) {
	result, err := choose(ctx, rows, menu, false)
	if err != nil {
		return -1, err
	}
	return result.Indices[0], nil
}

func (*fzf) Indices(ctx context.Context, rows []string, menu *Menu) ([]int, error) {
	result, err := choose(ctx, rows, menu, true)
	return result.Indices, err
}

func (*fzf) Choose(ctx context.Context, rows []string, menu *Menu) (Result, error) {
	return choose(ctx, rows, menu, menu.Multi)
}

func (*fzf) Walk(ctx context.Context, query string) ([]string, error) {
	picker := exec.CommandContext(ctx, "fzf", "--walker=file,dir,follow,hidden", "--multi", "--print0",
		"--scheme=path", "--tiebreak=pathname,index", "--keep-right", "--filepath-word",
		"--header", help(true, "accept", nil, headerWidth()),
		"--prompt", "Path > ", "--query="+query)
	picker.Stdin, picker.Stderr = os.Stdin, os.Stderr
	out, err := picker.Output()
	if err != nil || len(out) == 0 {
		return nil, exitError(err)
	}
	return strings.Split(strings.TrimSuffix(string(out), "\x00"), "\x00"), nil
}

func choose(ctx context.Context, rows []string, m *Menu, multi bool) (Result, error) {
	if len(rows) == 0 {
		if m.mode == history || m.mode == paths {
			return Result{}, ErrNoHistory
		}
		return Result{}, ErrEmpty
	}
	sep := "\n"
	if m.mode == history || m.mode == records {
		sep = "\x00"
	}
	result, err := output(ctx, rows, sep, m.args(multi)...)
	if err != nil {
		return Result{}, err
	}
	indices, key, err := parseSelection(rows, result, names(m.expected()), multi)
	return Result{Indices: indices, Key: key}, err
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
	case pairs:
		args = append(args, "--delimiter", `\x00`, "--with-nth", "{1}:{2}")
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
	args = append(args, "--header", m.header(multi, headerWidth()))
	if keys := m.expected(); len(keys) > 0 {
		args = append(args, "--expect", strings.Join(names(keys), ","))
	}
	return append(args, m.Preview.args()...)
}

func (*fzf) Input(ctx context.Context, prompt, text string, keys ...Key) (string, string, error) {
	args := []string{
		"--no-multi", "--prompt", prompt + " > ", "--disabled", "--print-query",
		"--query=" + text, "--header", help(false, "accept", keys, headerWidth()),
	}
	if len(keys) > 0 {
		args = append(args, "--expect", strings.Join(names(keys), ","))
	}
	rows := []string{" "}
	result, err := output(ctx, rows, "\x00", args...)
	if err != nil {
		return "", "", err
	}
	_, key, err := parseSelection(rows, result[1:], names(keys), false)
	return result[0], key, err
}

func headerWidth() int {
	const gutter = 2
	width, _, err := term.GetSize(int(os.Stderr.Fd()))
	if err != nil {
		return 0
	}
	return width - gutter
}

func (*fzf) Stream(ctx context.Context, input io.Reader, menu *Menu) (string, error) {
	cmd := exec.CommandContext(ctx, "fzf", menu.args(menu.Multi)...)
	cmd.Stdin, cmd.Stderr = input, os.Stderr
	out, err := cmd.Output()
	return strings.TrimSuffix(string(out), "\n"), exitError(err)
}
