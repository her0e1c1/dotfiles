package tmux

import (
	"errors"
	"net/url"
	"strings"
)

const escapes = "s|%|%25|;s|\n|%0A|;s|\t|%09|:"

func SplitFields(line string, count int) ([]string, error) {
	fields := strings.Split(line, "\t")
	if len(fields) != count || fields[0] == "" {
		return nil, errors.New("my tmux: unexpected tmux output")
	}
	for i := 1; i < len(fields); i++ {
		value, err := url.PathUnescape(fields[i])
		if err != nil {
			return nil, err
		}
		fields[i] = value
	}
	return fields, nil
}

const SavedFormat = "#{session_id}\t#{pid}\t#{" + escapes + "session_name}\t#{" + escapes + "@my_worktree}\t" +
	"#{" + escapes + "session_path}\t#{session_last_attached}\t#{window_id}\t#{automatic-rename}\t" +
	"#{" + escapes + "window_name}\t#{" + escapes + "window_layout}\t#{" + escapes + "pane_current_path}"

const SessionFormat = "#{session_id}\t#{" + escapes + "session_name}\t#{" + escapes + "@my_worktree}\t" +
	"#{pid}\t#{session_windows}\t#{session_attached}\t#{session_activity}\t" +
	"#{" + escapes + "pane_current_command}\t" +
	"#{?#{&&:#{window_active},#{pane_active}},#{" + escapes + "pane_current_path},}"

const PaneFormat = "#{session_id}:#{window_id}.#{pane_id}\t" +
	"#{" + escapes + "session_name}:#{window_index}.#{pane_index}\t" +
	"#{" + escapes + "window_name}\t" +
	"#{" + escapes + "pane_current_command}\t" +
	"#{" + escapes + "pane_current_path}"
