package tmux

import (
	"cmp"
	"context"
	"fmt"
	"io"
	"slices"
	"strconv"
	"strings"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/tmux"
	"github.com/her0e1c1/dotfiles/my/internal/cli/list"
	"github.com/her0e1c1/dotfiles/my/internal/core/lines"
)

type session struct {
	id, name, path, cwd, server, windows string
	attached                             bool
	activity                             int64
	commands                             []string
}

func readSessions(ctx context.Context) ([]session, error) {
	data, err := tmux.SessionPanes(ctx, tmux.SessionFormat)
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
		fields, err := tmux.SplitFields(line, fieldCount)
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

type sessionTable struct {
	sessions []session
	current  string
	now      time.Time
}

func (sessionTable) Header() []string {
	return []string{list.Mark(false, "SESSION"), "STATUS", "WINDOWS", "LAST ACTIVE", "COMMANDS"}
}

func (t sessionTable) Rows() [][]string {
	rows := make([][]string, len(t.sessions))
	for i := range t.sessions {
		s := &t.sessions[i]
		status := "detached"
		if s.attached {
			status = "attached"
		}
		rows[i] = []string{
			list.Mark(s.id == t.current, s.name), status, s.windows,
			lastActivity(t.now.Sub(time.Unix(s.activity, 0))),
			cmp.Or(strings.Join(lines.Unique(s.commands), ", "), "-"),
		}
	}
	return rows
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
	current, err := tmux.CurrentSession(ctx)
	if err != nil {
		return nil, "", err
	}
	return sessions, current, list.Write(out, sessionTable{sessions, current, time.Now()})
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
