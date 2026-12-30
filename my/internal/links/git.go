package links

import (
	"context"
	"errors"
	"os/exec"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/process"
)

func repositoryURLs(ctx context.Context) ([]entry, error) {
	inside, err := process.QuietOutput(ctx, "git", "rev-parse", "--is-inside-work-tree")
	if err != nil || inside != "true" {
		return nil, ctx.Err()
	}
	const pattern = "https?://"
	files, err := process.Output(ctx, "git", "grep", "--full-name", "--untracked", "--exclude-standard",
		"--no-color", "--no-column", "-InziE", pattern, "--", ":/")
	if err != nil {
		if exit, ok := errors.AsType[*exec.ExitError](err); !ok || exit.ExitCode() != 1 {
			return nil, err
		}
	}
	entries := fileURLs(files)
	log, err := process.Output(ctx, "git", "log", "--all", "--no-show-signature", "--no-notes", "--no-color",
		"-z", "-i", "-E", "--grep="+pattern, "--format=%h%x00%B", "--")
	if err != nil {
		return entries, err
	}
	return append(entries, commitURLs(log)...), nil
}

func fileURLs(data string) []entry {
	var entries []entry
	for data != "" {
		path, rest, _ := strings.Cut(data, "\x00")
		number, rest, _ := strings.Cut(rest, "\x00")
		line, next, _ := strings.Cut(rest, "\n")
		for _, address := range extractURLs(line) {
			entries = append(entries, entry{
				source:  "[repo] " + path + ":" + number,
				address: address,
				preview: line,
			})
		}
		data = next
	}
	return entries
}

func commitURLs(data string) []entry {
	var entries []entry
	for data != "" {
		hash, rest, _ := strings.Cut(data, "\x00")
		message, next, _ := strings.Cut(rest, "\x00")
		subject, _, _ := strings.Cut(message, "\n")
		for line := range strings.SplitSeq(message, "\n") {
			for _, address := range extractURLs(line) {
				preview := subject
				if line != subject {
					preview += "\n" + line
				}
				entries = append(entries, entry{
					source:  "[git] " + hash,
					address: address,
					preview: preview,
				})
			}
		}
		data = next
	}
	return entries
}
