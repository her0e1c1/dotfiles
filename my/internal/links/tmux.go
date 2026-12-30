package links

import (
	"cmp"
	"context"
	"fmt"
	"math"
	"os"
	"slices"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/process"
)

type pane struct {
	id, label string
	activity  int64
}

func panesByActivity(listing, current string) []pane {
	var panes []pane
	seen := make(map[string]bool)
	for line := range strings.SplitSeq(listing, "\n") {
		id, rest, _ := strings.Cut(line, "\t")
		stamp, label, ok := strings.Cut(rest, "\t")
		activity, err := strconv.ParseInt(stamp, 10, 64)
		if !ok || err != nil || seen[id] {
			continue
		}
		seen[id] = true
		if id == current {
			activity = math.MaxInt64
		}
		panes = append(panes, pane{id: id, label: label, activity: activity})
	}
	slices.SortStableFunc(panes, func(a, b pane) int { return cmp.Compare(b.activity, a.activity) })
	return panes
}

func paneURLs(label, text string) []entry {
	const contextLines = 1
	var entries []entry
	lines := strings.Split(text, "\n")
	for i, line := range slices.Backward(lines) {
		addresses := extractURLs(line)
		if len(addresses) == 0 {
			continue
		}
		preview := strings.Join(lines[max(0, i-contextLines):min(len(lines), i+1+contextLines)], "\n")
		for _, address := range addresses {
			entries = append(entries, entry{
				source:  "[tmux] " + label,
				address: strings.Clone(address),
				preview: preview,
			})
		}
	}
	return entries
}

func tmuxURLs(ctx context.Context) ([]entry, error) {
	const format = "#{pane_id}\t#{window_activity}\t#{session_name}:#{window_index}.#{pane_index}"
	listing, err := process.Output(ctx, "tmux", "list-panes", "-a", "-F", format)
	if err != nil {
		return nil, err
	}
	var entries []entry
	var failed error
	var captured bool
	for _, pane := range panesByActivity(listing, os.Getenv("TMUX_PANE")) {
		text, err := process.QuietOutput(ctx, "tmux", "capture-pane", "-p", "-J", "-S", "-", "-t", pane.id)
		if err != nil {
			if ctx.Err() != nil {
				return nil, ctx.Err()
			}
			failed = fmt.Errorf("capture tmux pane %s: %w", pane.label, err)
			continue
		}
		captured = true
		entries = append(entries, paneURLs(pane.label, text)...)
	}
	if !captured {
		return nil, failed
	}
	return entries, nil
}
