package tmux

import (
	"cmp"
	"context"
	"fmt"
	"math"
	"slices"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

type Screen struct{ Label, Text string }

type activePane struct {
	id, label string
	activity  int64
}

func panesByActivity(listing, current string) []activePane {
	var panes []activePane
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
		panes = append(panes, activePane{id: id, label: label, activity: activity})
	}
	slices.SortStableFunc(panes, func(a, b activePane) int { return cmp.Compare(b.activity, a.activity) })
	return panes
}

func Screens(ctx context.Context) ([]Screen, error) {
	if !inside() {
		return nil, nil
	}
	const format = "#{pane_id}\t#{window_activity}\t#{session_name}:#{window_index}.#{pane_index}"
	listing, err := process.Output(ctx, "tmux", "list-panes", "-a", "-F", format)
	if err != nil {
		return nil, err
	}
	var screens []Screen
	var failed error
	for _, pane := range panesByActivity(listing, CurrentPane()) {
		text, err := process.QuietOutput(ctx, "tmux", "capture-pane", "-p", "-J", "-S", "-", "-t", pane.id)
		if err != nil {
			if ctx.Err() != nil {
				return nil, ctx.Err()
			}
			failed = fmt.Errorf("capture tmux pane %s: %w", pane.label, err)
			continue
		}
		screens = append(screens, Screen{Label: pane.label, Text: text})
	}
	if len(screens) == 0 {
		return nil, failed
	}
	return screens, nil
}

func PanePreview(target string) string {
	return `printf '%s\n' "$(tmux capture-pane -p -t ` + target + `)"`
}
