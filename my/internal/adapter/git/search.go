package git

import (
	"context"
	"errors"
	"os/exec"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

func QuietInsideWorkTree(ctx context.Context) bool {
	inside, err := process.QuietOutput(ctx, "git", "rev-parse", "--is-inside-work-tree")
	return err == nil && inside == "true"
}

type GrepMatch struct {
	Path, Number, Text string
}

func GrepRepository(ctx context.Context, pattern string) ([]GrepMatch, error) {
	files, err := process.Output(ctx, "git", "grep", "--full-name", "--untracked", "--exclude-standard",
		"--no-color", "--no-column", "-InziE", pattern, "--", ":/")
	if err != nil {
		if exit, ok := errors.AsType[*exec.ExitError](err); !ok || exit.ExitCode() != 1 {
			return nil, err
		}
	}
	return parseGrep(files), nil
}

func parseGrep(data string) []GrepMatch {
	var matches []GrepMatch
	for data != "" {
		path, rest, _ := strings.Cut(data, "\x00")
		number, rest, _ := strings.Cut(rest, "\x00")
		text, next, _ := strings.Cut(rest, "\n")
		matches = append(matches, GrepMatch{Path: path, Number: number, Text: text})
		data = next
	}
	return matches
}

type CommitMessage struct {
	Hash, Message string
}

func SearchCommitMessages(ctx context.Context, pattern string) ([]CommitMessage, error) {
	log, err := process.Output(ctx, "git", "log", "--all", "--no-show-signature", "--no-notes", "--no-color",
		"-z", "-i", "-E", "--grep="+pattern, "--format=%h%x00%B", "--")
	if err != nil {
		return nil, err
	}
	return parseCommitMessages(log), nil
}

func parseCommitMessages(data string) []CommitMessage {
	var commits []CommitMessage
	for data != "" {
		hash, rest, _ := strings.Cut(data, "\x00")
		message, next, _ := strings.Cut(rest, "\x00")
		commits = append(commits, CommitMessage{Hash: hash, Message: message})
		data = next
	}
	return commits
}
