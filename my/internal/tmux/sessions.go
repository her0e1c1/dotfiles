package tmux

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

	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/lines"
	"github.com/her0e1c1/dotfiles/my/internal/process"
)

type session struct {
	id, name, path, cwd, server, windows string
	attached                             bool
	activity                             int64
	commands                             []string
}

const sessionFormat = "#{session_id}\t#{" + escapes + "session_name}\t#{" + escapes + "@my_worktree}\t" +
	"#{pid}\t#{session_windows}\t#{session_attached}\t#{session_activity}\t" +
	"#{" + escapes + "pane_current_command}\t" +
	"#{?#{&&:#{window_active},#{pane_active}},#{" + escapes + "pane_current_path},}"

func paneLines(ctx context.Context, format string) (string, error) {
	data, err := process.QuietOutput(ctx, "tmux", "list-panes", "-a", "-F", format)
	if exit, ok := errors.AsType[*exec.ExitError](err); ok {
		message := strings.TrimSpace(string(exit.Stderr))
		if message == "no current target" || strings.HasPrefix(message, "no server running on ") ||
			(strings.HasPrefix(message, "error connecting to ") && strings.HasSuffix(message, "(No such file or directory)")) {
			return "", nil
		}
		return "", fmt.Errorf("my tmux: %s", cmp.Or(message, exit.Error()))
	}
	return data, err
}

func readSessions(ctx context.Context) ([]session, error) {
	data, err := paneLines(ctx, sessionFormat)
	if err != nil || data == "" {
		return nil, err
	}
	return parseSessions(data)
}

func parseSessions(data string) ([]session, error) {
	var sessions []session
	byID := make(map[string]int)
	for line := range strings.SplitSeq(data, "\n") {
		const fieldCount = 9
		fields, err := splitFields(line, fieldCount)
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
			sessions = append(sessions, session{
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

func sessionRows(sessions []session, current string, now time.Time) (string, []string, error) {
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
		commands := cmp.Or(strings.Join(lines.Unique(s.commands), ", "), "-")
		if _, err := fmt.Fprintf(writer, "%s %s\t%s\t%s\t%s\t%s\n",
			marker, display(s.name), status, s.windows, age, display(commands)); err != nil {
			return "", nil, err
		}
	}
	if err := writer.Flush(); err != nil {
		return "", nil, err
	}
	rows := strings.Split(strings.TrimSuffix(table.String(), "\n"), "\n")
	return rows[0], rows[1:], nil
}

func currentSession(ctx context.Context) (string, error) {
	if pane := os.Getenv("TMUX_PANE"); pane != "" {
		return process.Output(ctx, "tmux", "display-message", "-p", "-t", pane, "#{session_id}")
	}
	if inside() {
		return process.Output(ctx, "tmux", "display-message", "-p", "#{session_id}")
	}
	return "", nil
}

func listSessions(ctx context.Context, out io.Writer) ([]session, string, error) {
	sessions, err := readSessions(ctx)
	if err != nil {
		return nil, "", err
	}
	if len(sessions) == 0 {
		_, err = fmt.Fprintln(out, "No sessions.")
		return nil, "", err
	}
	current, err := currentSession(ctx)
	if err != nil {
		return nil, "", err
	}
	header, rows, err := sessionRows(sessions, current, time.Now())
	if err != nil {
		return nil, "", err
	}
	_, err = fmt.Fprintln(out, header+"\n"+strings.Join(rows, "\n"))
	return sessions, current, err
}

func detachedSessions(sessions []session) []session {
	sessions = slices.DeleteFunc(sessions, func(s session) bool { return s.attached })
	slices.SortStableFunc(sessions, func(a, b session) int { return cmp.Compare(a.activity, b.activity) })
	return sessions
}

type WorktreeSession struct {
	Status, Commands string
	Enter            func(context.Context) error
}

func WorktreeSessions(ctx context.Context) (map[string]WorktreeSession, error) {
	sessions, err := readSessions(ctx)
	if err != nil {
		return nil, err
	}
	result := make(map[string]WorktreeSession)
	for i := range sessions {
		s := &sessions[i]
		path := s.path
		if path == "" {
			path = git.CheckoutAt(ctx, s.cwd).Root
		}
		if path == "" {
			continue
		}
		status := "detached"
		if s.attached {
			status = "attached"
		}
		result[path] = WorktreeSession{
			Status: status, Commands: strings.Join(s.commands, ", "),
			Enter: func(ctx context.Context) error { return enterWorktreeSession(ctx, s.id) },
		}
	}
	return result, nil
}

func SessionName(ctx context.Context) (string, error) {
	if !inside() {
		return "none", nil
	}
	args := []string{"display-message", "-p"}
	if pane := os.Getenv("TMUX_PANE"); pane != "" {
		args = append(args, "-t", pane)
	}
	return process.QuietOutput(ctx, "tmux", append(args, "#{session_name}")...)
}
