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

func fzf(ctx context.Context, rows []string, separator string, args ...string) ([]string, error) {
	selected, err := fzfOutput(ctx, rows, separator, args...)
	if err != nil {
		return nil, err
	}
	valid := make(map[string]bool, len(rows))
	for _, row := range rows {
		valid[row] = true
	}
	if slices.ContainsFunc(selected, func(row string) bool { return !valid[row] }) {
		return nil, errSelection
	}
	return selected, nil
}

func fzfCanceled(err error) bool {
	exit, ok := errors.AsType[*exec.ExitError](err)
	return ok && (exit.ExitCode() == 1 || exit.ExitCode() == interruptExit)
}

func singlePickArgs(prompt string, options ...string) []string {
	return append([]string{"--no-multi", "--prompt", prompt + " > "}, options...)
}

func pickIndex(ctx context.Context, rows []string, prompt string, options ...string) (int, error) {
	args := singlePickArgs(prompt, options...)
	selected, err := fzf(ctx, rows, "\n", args...)
	if fzfCanceled(err) {
		return -1, nil
	}
	if err != nil {
		return -1, err
	}
	return slices.Index(rows, selected[0]), nil
}

func pick(ctx context.Context, rows []string, action string, words []string, options ...string) ([]string, error) {
	if len(rows) == 0 {
		return nil, errNoHistory
	}
	args := []string{
		"--scheme=history", "--read0", "--print0", "--prompt", action + " > ", "--query", strings.Join(words, " "),
	}
	return fzf(ctx, rows, "\x00", slices.Concat(args, options)...)
}

func pickNavigation(ctx context.Context, rows []string, prompt string, options ...string) (int, bool, error) {
	args := singlePickArgs(prompt, "--read0", "--print0", "--delimiter", `\t`,
		"--with-shell", "sh -c", "--bind", previewBinding, "--expect", copyKey)
	result, err := fzfOutput(ctx, rows, "\x00", slices.Concat(args, options)...)
	if err != nil {
		return -1, false, err
	}
	return navigationSelection(rows, result)
}

func navigationSelection(rows, result []string) (int, bool, error) {
	const keyAndRow = 2
	if len(result) != keyAndRow || (result[0] != "" && result[0] != copyKey) {
		return -1, false, errSelection
	}
	index := slices.Index(rows, result[1])
	if index < 0 {
		return -1, false, errSelection
	}
	return index, result[0] == copyKey, nil
}

func pickPaths(ctx context.Context, query string) ([]byte, error) {
	picker := exec.CommandContext(ctx, "fzf", "--walker=file,dir,follow,hidden", "--multi", "--print0",
		"--scheme=path", "--tiebreak=pathname,index", "--keep-right", "--filepath-word",
		"--header", multiSelectHeader+"   Enter: accept",
		"--prompt", "Path > ", "--query="+query)
	picker.Stdin, picker.Stderr = os.Stdin, os.Stderr
	return picker.Output()
}
