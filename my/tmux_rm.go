package main

import (
	"context"
	"errors"
	"fmt"
	"os"
	"slices"
	"strings"
	"time"

	"github.com/spf13/cobra"
)

func tmuxRemoveCommand() *cobra.Command {
	return &cobra.Command{
		Use:   "rm [--] [query]",
		Short: "Confirm and close detached sessions" + multiSelectHelp,
		Long: `Pick detached sessions in fzf, least recently active first.
Use Tab to select multiple sessions. Ctrl-V previews the active pane.
Enter asks once before closing the selected sessions and stopping their processes.
Remove closed sessions from the restore list. Git worktrees and branches
stay intact. Sessions that become attached are skipped.`,
		Example: "  my t rm\n  my t rm login",
		RunE: func(cmd *cobra.Command, words []string) error {
			return removeTmuxSessions(cmd.Context(), words)
		},
	}
}

func removeTmuxSessions(ctx context.Context, words []string) error {
	sessions, err := readTmuxSessions(ctx)
	if err != nil {
		return err
	}
	sessions = detachedSessions(sessions)
	if len(sessions) == 0 {
		_, err = fmt.Fprintln(os.Stderr, "No detached sessions.")
		return err
	}
	targets, err := pickDetachedSessions(ctx, sessions, words)
	if err != nil {
		return err
	}
	var failures []error
	var closed []string
	for _, s := range targets {
		if err := s.closeDetached(ctx); err != nil {
			failures = append(failures, err)
		} else if s.path != "" {
			closed = append(closed, s.path)
		}
	}
	return errors.Join(errors.Join(failures...), forgetWorktreeSessions(closed))
}

func pickDetachedSessions(ctx context.Context, sessions []tmuxSession, words []string) ([]*tmuxSession, error) {
	header, rows, err := tmuxSessionRows(sessions, "", time.Now())
	if err != nil {
		return nil, err
	}
	for i := range rows {
		rows[i] = sessions[i].id + "\t" + rows[i]
	}
	selected, err := pick(ctx, rows, "Remove session", words, "--multi", "--no-sort", "--delimiter", `\t`,
		"--with-nth=2..", "--header", markHeader+"   Ctrl-V: preview\n"+header, "--with-shell", "sh -c",
		"--preview", `printf '%s\n' "$(tmux capture-pane -p -t {1}:)"`, "--preview-window", "down,12,hidden,follow",
		"--bind", previewBinding)
	if err != nil {
		return nil, err
	}
	var prompt strings.Builder
	var targets []*tmuxSession
	for _, row := range selected {
		targets = append(targets, &sessions[slices.Index(rows, row)])
		_, label, _ := strings.Cut(row, "\t")
		prompt.WriteString(label + "\n")
	}
	ok, err := confirm(prompt.String() + "Close these sessions and stop their processes? [y/N] ")
	if err != nil || !ok {
		return nil, err
	}
	return targets, nil
}

func (s *tmuxSession) closeDetached(ctx context.Context) error {
	condition := "#{==:#{pid}:#{session_attached}," + s.server + ":0}"
	result, err := output(ctx, "tmux", "if-shell", "-F", "-t", s.id+":", condition,
		"kill-session -t '"+s.id+"'", "display-message -p skipped")
	if err != nil {
		return err
	}
	if result != "" {
		return fmt.Errorf("my tmux rm: skipped %q (attached or no longer available)", s.name)
	}
	return nil
}
