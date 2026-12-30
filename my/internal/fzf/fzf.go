package fzf

import (
	"context"
	"errors"
	"os"
	"os/exec"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/process"
)

const (
	CopyKey           = "ctrl-y"
	PreviewBinding    = "ctrl-v:toggle-preview"
	MultiSelectHelp   = " (Tab to select multiple)"
	MultiSelectHeader = "Tab: select multiple"
	MarkHeader        = MultiSelectHeader + "   Enter: prompt for confirmation"
)

var (
	ErrNoHistory = errors.New("History is empty.")
	ErrSelection = errors.New("Unexpected selection from fzf.")
)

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

func readIndices(ctx context.Context, rows []string, separator string, args ...string) ([]int, error) {
	selected, err := output(ctx, rows, separator, args...)
	if err != nil {
		return nil, err
	}
	return selectionIndices(rows, selected)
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

func ValuesAt[T any](values []T, indices []int) []T {
	selected := make([]T, len(indices))
	for i, index := range indices {
		selected[i] = values[index]
	}
	return selected
}

func Canceled(err error) bool {
	exit, ok := errors.AsType[*exec.ExitError](err)
	return ok && (exit.ExitCode() == 1 || exit.ExitCode() == process.InterruptExit)
}

func pickArgs(prompt string, multi bool, options ...string) []string {
	mode := "--no-multi"
	if multi {
		mode = "--multi"
	}
	return append([]string{mode, "--prompt", prompt + " > "}, options...)
}

func PickRaw(ctx context.Context, rows []string, prompt string, multi bool, options ...string) ([]string, error) {
	args := pickArgs(prompt, multi, options...)
	return output(ctx, rows, "\x00", args...)
}

func PickLine(ctx context.Context, rows []string, args ...string) (string, error) {
	indices, err := readIndices(ctx, rows, "\n", args...)
	if err != nil {
		return "", err
	}
	return rows[indices[0]], nil
}

func PickIndex(ctx context.Context, rows []string, prompt string, options ...string) (int, error) {
	args := pickArgs(prompt, false, options...)
	indices, err := readIndices(ctx, rows, "\n", args...)
	if Canceled(err) {
		return -1, nil
	}
	if err != nil {
		return -1, err
	}
	return indices[0], nil
}

func Pick(ctx context.Context, rows []string, action string, words []string, options ...string) ([]string, error) {
	indices, err := PickIndices(ctx, rows, action, words, options...)
	if err != nil {
		return nil, err
	}
	return ValuesAt(rows, indices), nil
}

func PickIndices(ctx context.Context, rows []string, action string, words []string, options ...string) ([]int, error) {
	if len(rows) == 0 {
		return nil, ErrNoHistory
	}
	args := []string{
		"--scheme=history", "--prompt", action + " > ", "--query", strings.Join(words, " "),
	}
	return readIndices(ctx, rows, "\x00", slices.Concat(args, options)...)
}

func PickNavigation(ctx context.Context, rows []string, prompt string, options ...string) (int, bool, error) {
	args := []string{"--delimiter", `\t`, "--with-shell", "sh -c", "--bind", PreviewBinding}
	indices, copyRequested, err := PickWithCopy(ctx, rows, prompt, "\x00", false, slices.Concat(args, options)...)
	if err != nil {
		return -1, false, err
	}
	return indices[0], copyRequested, nil
}

func PickWithCopy(
	ctx context.Context, rows []string, prompt, separator string, multi bool, options ...string,
) ([]int, bool, error) {
	args := pickArgs(prompt, multi, "--expect", CopyKey)
	result, err := output(ctx, rows, separator, slices.Concat(args, options)...)
	if err != nil {
		return nil, false, err
	}
	return keyedSelection(rows, result, multi)
}

func keyedSelection(rows, result []string, multi bool) ([]int, bool, error) {
	if len(result) == 0 || (result[0] != "" && result[0] != CopyKey) {
		return nil, false, ErrSelection
	}
	selected := result[1:]
	if !multi && len(selected) != 1 {
		return nil, false, ErrSelection
	}
	indices, err := selectionIndices(rows, selected)
	if err != nil {
		return nil, false, err
	}
	return indices, result[0] == CopyKey, nil
}

func WalkPaths(ctx context.Context, query string) ([]byte, error) {
	picker := exec.CommandContext(ctx, "fzf", "--walker=file,dir,follow,hidden", "--multi", "--print0",
		"--scheme=path", "--tiebreak=pathname,index", "--keep-right", "--filepath-word",
		"--header", MultiSelectHeader+"   Enter: accept",
		"--prompt", "Path > ", "--query="+query)
	picker.Stdin, picker.Stderr = os.Stdin, os.Stderr
	return picker.Output()
}
