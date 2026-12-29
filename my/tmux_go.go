package main

import (
	"cmp"
	"context"
	"errors"
	"slices"
	"strings"
	"time"
)

type tmuxScope struct {
	here, elsewhere bool
}

func (s tmuxScope) scoped() bool {
	return s.here || s.elsewhere
}

func (s tmuxScope) matches(current, repo string) bool {
	switch {
	case s.here:
		return repo == current
	case s.elsewhere:
		return repo != "" && repo != current
	default:
		return true
	}
}

func (s tmuxScope) checkouts(ctx context.Context, paths []string, includeLinked bool) (map[string]gitCheckout, error) {
	var current string
	if s.scoped() {
		current = checkoutAt(ctx, ".").commonDir
		if current == "" {
			return nil, errors.New("my tmux go: run inside a Git worktree to use --here or --elsewhere")
		}
	}
	paths = unique(paths)
	trees, err := readGitInOrder(ctx, paths, func(path string) (gitCheckout, error) {
		return checkoutAt(ctx, path), nil
	})
	if err != nil {
		return nil, err
	}
	checkouts := make(map[string]gitCheckout, len(paths))
	if !s.scoped() {
		checkouts[""] = gitCheckout{}
	}
	for i, tree := range trees {
		if (includeLinked || !tree.linked) && s.matches(current, tree.commonDir) {
			checkouts[paths[i]] = tree
		}
	}
	return checkouts, nil
}

func (s *tmuxSession) directory() string {
	return cmp.Or(s.path, s.cwd)
}

func otherTmuxSessions(sessions []tmuxSession, current string, checkouts map[string]gitCheckout) []tmuxSession {
	sessions = slices.DeleteFunc(sessions, func(s tmuxSession) bool {
		_, included := checkouts[s.directory()]
		return s.id == current || checkouts != nil && !included
	})
	slices.SortStableFunc(sessions, func(a, b tmuxSession) int {
		return cmp.Compare(b.activity, a.activity)
	})
	return sessions
}

func jumpToSession(ctx context.Context, scope tmuxScope, worktree bool, words []string) error {
	sessions, err := readTmuxSessions(ctx)
	if err != nil {
		return err
	}
	if len(sessions) == 0 && !scope.scoped() && len(words) == 0 {
		return addWorktreeSession(ctx, "", true)
	}
	current, err := currentTmuxSession(ctx)
	if err != nil {
		return err
	}
	var checkouts map[string]gitCheckout
	if scope.scoped() || !worktree {
		paths := make([]string, len(sessions))
		for i := range sessions {
			paths[i] = sessions[i].directory()
		}
		checkouts, err = scope.checkouts(ctx, paths, worktree)
		if err != nil {
			return err
		}
	}
	return pickTmuxSession(ctx, otherTmuxSessions(sessions, current, checkouts), words)
}

func pickTmuxSession(ctx context.Context, sessions []tmuxSession, words []string) error {
	if len(sessions) == 0 {
		return errors.New("my tmux: no other sessions found")
	}
	if len(sessions) == 1 && len(words) == 0 {
		return enterWorktreeSession(ctx, sessions[0].id, sessions[0].path)
	}
	header, rows, err := tmuxSessionRows(sessions, "", time.Now())
	if err != nil {
		return err
	}
	choices := make([]tmuxChoice, len(sessions))
	for i := range sessions {
		choices[i] = tmuxChoice{target: sessions[i].id + ":", path: sessions[i].directory(), row: rows[i]}
	}
	index, err := pickTmuxTarget(ctx, choices, words, "Session", "\n"+header)
	if err != nil || index < 0 {
		return err
	}
	return enterWorktreeSession(ctx, sessions[index].id, sessions[index].path)
}

type tmuxChoice struct {
	target, path, row string
}

func pickTmuxTarget(ctx context.Context, choices []tmuxChoice, words []string, prompt, header string) (int, error) {
	rows := make([]string, len(choices))
	for i := range choices {
		rows[i] = choices[i].target + "\t" + choices[i].row
	}
	result, err := fzfOutput(ctx, rows, "\x00", "--scheme=history", "--read0", "--print0", "--no-multi",
		"--prompt", prompt+" > ", "--query", strings.Join(words, " "), "--delimiter", `\t`, "--with-nth=2..",
		"--header", "Enter: jump   Ctrl-V: preview   Ctrl-Y: copy path"+header, "--with-shell", "sh -c",
		"--preview", `printf '%s\n' "$(tmux capture-pane -p -t {1})"`, "--preview-window", "down,12,hidden,follow",
		"--bind", previewBinding, "--expect", copyKey)
	if err != nil {
		return -1, err
	}
	const keyAndRow = 2
	if len(result) != keyAndRow {
		return -1, errSelection
	}
	index := slices.Index(rows, result[1])
	if index < 0 {
		return -1, errSelection
	}
	switch result[0] {
	case copyKey:
		return -1, copyToClipboard(ctx, strings.NewReader(choices[index].path))
	case "":
		return index, nil
	default:
		return -1, errSelection
	}
}
