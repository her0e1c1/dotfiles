package main

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"io"
	"os"
	"os/exec"
	"slices"
	"strconv"
	"strings"
	"text/tabwriter"
	"time"
)

type tmuxSession struct {
	id, name, path, cwd, server, windows string
	attached                             bool
	activity                             int64
	commands                             []string
}

const sessionFormat = "#{session_id}\t#{" + tmuxEscapes + "session_name}\t#{" + tmuxEscapes + "@my_worktree}\t" +
	"#{pid}\t#{session_windows}\t#{session_attached}\t#{session_activity}\t" +
	"#{" + tmuxEscapes + "pane_current_command}\t" +
	"#{?#{&&:#{window_active},#{pane_active}},#{" + tmuxEscapes + "pane_current_path},}"

func readTmuxSessions(ctx context.Context) ([]tmuxSession, error) {
	data, err := quietOutput(ctx, "tmux", "list-panes", "-a", "-F", sessionFormat)
	if exit, ok := errors.AsType[*exec.ExitError](err); ok {
		message := strings.TrimSpace(string(exit.Stderr))
		if message == "no current target" || strings.HasPrefix(message, "no server running on ") ||
			(strings.HasPrefix(message, "error connecting to ") && strings.HasSuffix(message, "(No such file or directory)")) {
			return nil, nil
		}
		return nil, fmt.Errorf("my tmux: %s", cmp.Or(message, exit.Error()))
	}
	if err != nil || data == "" {
		return nil, err
	}
	return parseTmuxSessions(data)
}

func parseTmuxSessions(data string) ([]tmuxSession, error) {
	var sessions []tmuxSession
	byID := make(map[string]int)
	for line := range strings.SplitSeq(data, "\n") {
		const fieldCount = 9
		fields, err := tmuxFields(line, fieldCount)
		if err != nil {
			return nil, err
		}
		i, found := byID[fields[0]]
		if !found {
			activity, err := strconv.ParseInt(fields[6], 10, 64)
			if err != nil {
				return nil, err
			}
			i = len(sessions)
			byID[fields[0]] = i
			sessions = append(sessions, tmuxSession{
				id: fields[0], name: fields[1], path: fields[2], cwd: "", server: fields[3], windows: fields[4],
				attached: fields[5] != "0", activity: activity, commands: nil,
			})
		}
		s := &sessions[i]
		s.commands = append(s.commands, fields[7])
		s.cwd = cmp.Or(fields[8], s.cwd)
	}
	return sessions, nil
}

func lastActivity(age time.Duration) string {
	const day = 24 * time.Hour
	switch {
	case age < time.Minute:
		return "now"
	case age < time.Hour:
		return fmt.Sprintf("%dm ago", age/time.Minute)
	case age < day:
		return fmt.Sprintf("%dh ago", age/time.Hour)
	default:
		return fmt.Sprintf("%dd ago", age/day)
	}
}

func tmuxSessionRows(sessions []tmuxSession, current string, now time.Time) (string, []string, error) {
	var table strings.Builder
	const padding = 2
	writer := tabwriter.NewWriter(&table, 0, 0, padding, ' ', 0)
	if _, err := fmt.Fprintln(writer, "  SESSION\tSTATUS\tWINDOWS\tLAST ACTIVE\tCOMMANDS"); err != nil {
		return "", nil, err
	}
	for i := range sessions {
		s := &sessions[i]
		marker, status := " ", "detached"
		if s.id == current {
			marker = "*"
		}
		if s.attached {
			status = "attached"
		}
		age := lastActivity(now.Sub(time.Unix(s.activity, 0)))
		commands := cmp.Or(strings.Join(unique(s.commands), ", "), "-")
		if _, err := fmt.Fprintf(writer, "%s %s\t%s\t%s\t%s\t%s\n",
			marker, tmuxDisplay(s.name), status, s.windows, age, tmuxDisplay(commands)); err != nil {
			return "", nil, err
		}
	}
	if err := writer.Flush(); err != nil {
		return "", nil, err
	}
	lines := strings.Split(strings.TrimSuffix(table.String(), "\n"), "\n")
	return lines[0], lines[1:], nil
}

func currentTmuxSession(ctx context.Context) (string, error) {
	if pane := os.Getenv("TMUX_PANE"); pane != "" {
		return output(ctx, "tmux", "display-message", "-p", "-t", pane, "#{session_id}")
	}
	if os.Getenv("TMUX") != "" {
		return output(ctx, "tmux", "display-message", "-p", "#{session_id}")
	}
	return "", nil
}

func listTmuxSessions(ctx context.Context, out io.Writer) ([]tmuxSession, string, error) {
	sessions, err := readTmuxSessions(ctx)
	if err != nil {
		return nil, "", err
	}
	if len(sessions) == 0 {
		_, err = fmt.Fprintln(out, "No sessions.")
		return nil, "", err
	}
	current, err := currentTmuxSession(ctx)
	if err != nil {
		return nil, "", err
	}
	header, rows, err := tmuxSessionRows(sessions, current, time.Now())
	if err != nil {
		return nil, "", err
	}
	_, err = fmt.Fprintln(out, header+"\n"+strings.Join(rows, "\n"))
	return sessions, current, err
}

func detachedSessions(sessions []tmuxSession) []tmuxSession {
	sessions = slices.DeleteFunc(sessions, func(s tmuxSession) bool { return s.attached })
	slices.SortStableFunc(sessions, func(a, b tmuxSession) int { return cmp.Compare(a.activity, b.activity) })
	return sessions
}
