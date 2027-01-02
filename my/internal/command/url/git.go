package urlcmd

import (
	"context"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
)

func repositoryURLs(ctx context.Context) ([]entry, error) {
	if !git.QuietInsideWorkTree(ctx) {
		return nil, ctx.Err()
	}
	const pattern = "https?://"
	matches, err := git.GrepRepository(ctx, pattern)
	if err != nil {
		return nil, err
	}
	entries := fileURLs(matches)
	commits, err := git.SearchCommitMessages(ctx, pattern)
	if err != nil {
		return entries, err
	}
	return append(entries, commitURLs(commits)...), nil
}

func fileURLs(matches []git.GrepMatch) []entry {
	var entries []entry
	for _, match := range matches {
		for _, address := range extractURLs(match.Text) {
			entries = append(entries, entry{
				source:  "[repo] " + match.Path + ":" + match.Number,
				address: address,
				preview: match.Text,
			})
		}
	}
	return entries
}

func commitURLs(commits []git.CommitMessage) []entry {
	var entries []entry
	for _, commit := range commits {
		subject, _, _ := strings.Cut(commit.Message, "\n")
		for line := range strings.SplitSeq(commit.Message, "\n") {
			for _, address := range extractURLs(line) {
				preview := subject
				if line != subject {
					preview += "\n" + line
				}
				entries = append(entries, entry{
					source:  "[git] " + commit.Hash,
					address: address,
					preview: preview,
				})
			}
		}
	}
	return entries
}
