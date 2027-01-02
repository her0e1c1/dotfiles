package tmux

import (
	"context"
	"errors"
	"fmt"
	"os"
	"strings"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/list"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

func (c commands) removeCommand() *cobra.Command {
	return &cobra.Command{
		Use:   "rm [--] [query]",
		Short: "Confirm and close detached sessions" + picker.MultiSelectHelp,
		Long: `Pick detached sessions in fzf, least recently active first.
Use Tab to select multiple sessions. Ctrl-V previews the active pane.
Enter asks once before closing the selected sessions and stopping their processes.
Remove closed sessions from the restore list. Git worktrees and branches
stay intact. Sessions that become attached are skipped.`,
		Example: "  my tmux rm\n  my tmux rm login",
		RunE: func(cmd *cobra.Command, words []string) error {
			return c.removeSessions(cmd.Context(), words)
		},
	}
}

func (c commands) removeSessions(ctx context.Context, words []string) error {
	sessions, err := readSessions(ctx)
	if err != nil {
		return err
	}
	sessions = detachedSessions(sessions)
	if len(sessions) == 0 {
		_, err = fmt.Fprintln(os.Stderr, "No detached sessions.")
		return err
	}
	targets, prompt, err := c.pickDetachedSessions(ctx, sessions, words)
	if err != nil {
		return err
	}
	return confirmClose(ctx, targets, prompt)
}

func confirmClose(ctx context.Context, targets []*session, listing string) error {
	ok, err := process.Confirm(listing + "Close these sessions and stop their processes? [y/N] ")
	if err != nil || !ok {
		return err
	}
	var failures []error
	var closed []*session
	for _, s := range targets {
		if err := s.close(ctx, true); err != nil {
			failures = append(failures, err)
		} else {
			closed = append(closed, s)
		}
	}
	return errors.Join(errors.Join(failures...), forgetSessions(closed))
}

func (c commands) pickDetachedSessions(
	ctx context.Context, sessions []session, words []string,
) ([]*session, string, error) {
	header, rows := list.Format(sessionTable{sessions, "", time.Now()})
	for i := range rows {
		rows[i] = sessions[i].id + "\t" + rows[i]
	}
	menu := picker.History("Remove session", words)
	menu.KeepOrder = true
	menu.Header = picker.MarkHeader + "   Ctrl-V: preview\n" + header
	menu.Preview = picker.Pane(`printf '%s\n' "$(tmux capture-pane -p -t ` + picker.ID + `:)"`)
	indices, err := c.pick.Indices(ctx, rows, menu)
	if err != nil {
		return nil, "", err
	}
	var prompt strings.Builder
	targets := make([]*session, len(indices))
	for i, index := range indices {
		targets[i] = &sessions[index]
		_, label, _ := strings.Cut(rows[index], "\t")
		prompt.WriteString(label + "\n")
	}
	return targets, prompt.String(), nil
}

func purgeCommand() *cobra.Command {
	return &cobra.Command{
		Use:   cli.PurgeAction,
		Short: "Close all sessions on this tmux server after confirmation",
		Long: `List all sessions on this server and ask once before closing them.
This disconnects attached clients and stops processes in the listed sessions.
The current session closes last. Sessions are saved before closing, and
Git worktrees, branches and the list used by my tmux restore stay intact.`,
		Example: "  my tmux purge",
		Args:    cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error {
			return purgeSessions(cmd.Context())
		},
	}
}

func purgeSessions(ctx context.Context) error {
	sessions, current, err := listSessions(ctx, os.Stderr)
	if err != nil || len(sessions) == 0 {
		return err
	}
	ok, err := process.Confirm("Close all listed sessions, disconnect clients and stop their processes? [y/N] ")
	if err != nil || !ok {
		return err
	}
	if err := saveSessions(ctx, ""); err != nil {
		process.Report(fmt.Errorf("my tmux: could not save sessions for restore: %w", err))
	}
	var caller *session
	for i := range sessions {
		if sessions[i].id == current {
			caller = &sessions[i]
			continue
		}
		if err := sessions[i].close(ctx, false); err != nil {
			return err
		}
	}
	if caller != nil {
		return caller.close(ctx, false)
	}
	return nil
}

func (s *session) close(ctx context.Context, detachedOnly bool) error {
	condition := "#{==:#{pid}," + s.server + "}"
	if detachedOnly {
		condition = "#{==:#{pid}:#{session_attached}," + s.server + ":0}"
	}
	result, err := process.Output(ctx, "tmux", "if-shell", "-F", "-t", s.id+":", condition,
		"kill-session -t '"+s.id+"'", "display-message -p skipped")
	if err != nil {
		return err
	}
	if result == "" {
		return nil
	}
	if detachedOnly {
		return fmt.Errorf("my tmux rm: skipped %q (attached or no longer available)", s.name)
	}
	return fmt.Errorf("my tmux purge: skipped %q (server changed)", s.name)
}
