package main

import (
	"errors"
	"os"
	"os/exec"
	"slices"
	"strings"
)

var (
	errNoHistory = errors.New("History is empty.")
	errSelection = errors.New("Unexpected selection from fzf.")
)

// fzf returns the rows that the user chose. No row may contain the separator.
func fzf(rows []string, separator string, args ...string) ([]string, error) {
	input := strings.Join(rows, separator)
	if separator == "\n" && input != "" {
		input += "\n"
	}
	picker := exec.Command("fzf", args...)
	picker.Stdin = strings.NewReader(input)
	picker.Stderr = os.Stderr
	out, err := picker.Output()
	if err != nil {
		return nil, err
	}
	if len(out) == 0 {
		return nil, errFailed
	}
	selected := strings.Split(strings.TrimSuffix(string(out), separator), separator)
	valid := make(map[string]bool, len(rows))
	for _, row := range rows {
		valid[row] = true
	}
	if slices.ContainsFunc(selected, func(row string) bool { return !valid[row] }) {
		return nil, errSelection
	}
	return selected, nil
}

func pick(rows []string, action string, words []string, options ...string) ([]string, error) {
	if len(rows) == 0 {
		return nil, errNoHistory
	}
	// Keep multiline commands together in both directions.
	args := []string{"--scheme=history", "--read0", "--print0", "--prompt", action + " > ", "--query", strings.Join(words, " ")}
	return fzf(rows, "\x00", append(args, options...)...)
}
