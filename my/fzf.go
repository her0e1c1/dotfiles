package main

import (
	"context"
	"errors"
	"os"
	"os/exec"
	"slices"
	"strings"
)

const (
	copyKey           = "ctrl-y"
	previewBinding    = "ctrl-v:toggle-preview"
	multiSelectHelp   = " (Tab to select multiple)"
	multiSelectHeader = "Tab: select multiple"
	markHeader        = multiSelectHeader + "   Enter: prompt for confirmation"
)

var (
	errNoHistory = errors.New("History is empty.")
	errSelection = errors.New("Unexpected selection from fzf.")
)

func fzfOutput(ctx context.Context, rows []string, separator string, args ...string) ([]string, error) {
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
		return nil, errFailed
	}
	return strings.Split(strings.TrimSuffix(string(out), separator), separator), nil
}

func fzfIndices(ctx context.Context, rows []string, separator string, args ...string) ([]int, error) {
	selected, err := fzfOutput(ctx, rows, separator, args...)
	if err != nil {
		return nil, err
	}
	return selectionIndices(rows, selected)
}

func selectionIndices(rows, selected []string) ([]int, error) {
	switch len(selected) {
	case 0:
		return nil, errSelection
	case 1:
		i := slices.Index(rows, selected[0])
		if i < 0 {
			return nil, errSelection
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
			return nil, errSelection
		}
		indices[i] = index
	}
	return indices, nil
}

func valuesAt[T any](values []T, indices []int) []T {
	selected := make([]T, len(indices))
	for i, index := range indices {
		selected[i] = values[index]
	}
	return selected
}

func fzfCanceled(err error) bool {
	exit, ok := errors.AsType[*exec.ExitError](err)
	return ok && (exit.ExitCode() == 1 || exit.ExitCode() == interruptExit)
}

func singlePickArgs(prompt string, options ...string) []string {
	return append([]string{"--no-multi", "--prompt", prompt + " > "}, options...)
}

func pickLine(ctx context.Context, rows []string, args ...string) (string, error) {
	indices, err := fzfIndices(ctx, rows, "\n", args...)
	if err != nil {
		return "", err
	}
	return rows[indices[0]], nil
}

func pickIndex(ctx context.Context, rows []string, prompt string, options ...string) (int, error) {
	args := singlePickArgs(prompt, options...)
	indices, err := fzfIndices(ctx, rows, "\n", args...)
	if fzfCanceled(err) {
		return -1, nil
	}
	if err != nil {
		return -1, err
	}
	return indices[0], nil
}

func pick(ctx context.Context, rows []string, action string, words []string, options ...string) ([]string, error) {
	indices, err := pickIndices(ctx, rows, action, words, options...)
	if err != nil {
		return nil, err
	}
	return valuesAt(rows, indices), nil
}

func pickIndices(ctx context.Context, rows []string, action string, words []string, options ...string) ([]int, error) {
	if len(rows) == 0 {
		return nil, errNoHistory
	}
	args := []string{
		"--scheme=history", "--read0", "--print0", "--prompt", action + " > ", "--query", strings.Join(words, " "),
	}
	return fzfIndices(ctx, rows, "\x00", slices.Concat(args, options)...)
}

func pickNavigation(ctx context.Context, rows []string, prompt string, options ...string) (int, bool, error) {
	args := singlePickArgs(prompt, "--read0", "--print0", "--delimiter", `\t`,
		"--with-shell", "sh -c", "--bind", previewBinding, "--expect", copyKey)
	result, err := fzfOutput(ctx, rows, "\x00", slices.Concat(args, options)...)
	if err != nil {
		return -1, false, err
	}
	indices, copyRequested, err := keyedSelection(rows, result, false)
	if err != nil {
		return -1, false, err
	}
	return indices[0], copyRequested, nil
}

func keyedSelection(rows, result []string, multi bool) ([]int, bool, error) {
	if len(result) == 0 || (result[0] != "" && result[0] != copyKey) {
		return nil, false, errSelection
	}
	selected := result[1:]
	if !multi && len(selected) != 1 {
		return nil, false, errSelection
	}
	indices, err := selectionIndices(rows, selected)
	if err != nil {
		return nil, false, err
	}
	return indices, result[0] == copyKey, nil
}

func pickPaths(ctx context.Context, query string) ([]byte, error) {
	picker := exec.CommandContext(ctx, "fzf", "--walker=file,dir,follow,hidden", "--multi", "--print0",
		"--scheme=path", "--tiebreak=pathname,index", "--keep-right", "--filepath-word",
		"--header", multiSelectHeader+"   Enter: accept",
		"--prompt", "Path > ", "--query="+query)
	picker.Stdin, picker.Stderr = os.Stdin, os.Stderr
	return picker.Output()
}
