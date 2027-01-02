package tmux

import (
	"cmp"
	"context"
	"errors"
	"slices"
	"strings"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/list"

	"github.com/her0e1c1/dotfiles/my/internal/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/lines"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
)

type scopeFilter struct {
	here, elsewhere bool
}

func (s scopeFilter) scoped() bool {
	return s.here || s.elsewhere
}

func (s scopeFilter) matches(current, repo string) bool {
	switch {
	case s.here:
		return repo == current
	case s.elsewhere:
		return repo != "" && repo != current
	default:
		return true
	}
}

func (s scopeFilter) checkouts(
	ctx context.Context, paths []string, includeLinked bool,
) (map[string]git.Checkout, error) {
	var current string
	if s.scoped() {
		current = git.CheckoutAt(ctx, ".").CommonDir
		if current == "" {
			return nil, errors.New("my tmux go: run inside a Git worktree to use --here or --elsewhere")
		}
	}
	paths = lines.Unique(paths)
	trees, err := git.ReadCheckouts(ctx, paths)
	if err != nil {
		return nil, err
	}
	checkouts := make(map[string]git.Checkout, len(paths))
	if !s.scoped() {
		checkouts[""] = git.Checkout{}
	}
	for i, tree := range trees {
		if (includeLinked || !tree.Linked) && s.matches(current, tree.CommonDir) {
			checkouts[paths[i]] = tree
		}
	}
	return checkouts, nil
}

func (s *session) directory() string {
	return cmp.Or(s.path, s.cwd)
}

func otherSessions(sessions []session, current string, checkouts map[string]git.Checkout) []session {
	sessions = slices.DeleteFunc(sessions, func(s session) bool {
		_, included := checkouts[s.directory()]
		return s.id == current || checkouts != nil && !included
	})
	slices.SortStableFunc(sessions, func(a, b session) int {
		return cmp.Compare(b.activity, a.activity)
	})
	return sessions
}

func (c commands) jumpToSession(ctx context.Context, scope scopeFilter, worktree bool, words []string) error {
	sessions, err := readSessions(ctx)
	if err != nil {
		return err
	}
	if len(sessions) > 0 || scope.scoped() {
		sessions, err = visibleSessions(ctx, sessions, scope, worktree)
		if err != nil {
			return err
		}
	}
	return c.pickSession(ctx, sessions, words)
}

func visibleSessions(ctx context.Context, sessions []session, scope scopeFilter, worktree bool) ([]session, error) {
	current, err := currentSession(ctx)
	if err != nil {
		return nil, err
	}
	var checkouts map[string]git.Checkout
	if scope.scoped() || !worktree {
		paths := make([]string, len(sessions))
		for i := range sessions {
			paths[i] = sessions[i].directory()
		}
		checkouts, err = scope.checkouts(ctx, paths, worktree)
		if err != nil {
			return nil, err
		}
	}
	return otherSessions(sessions, current, checkouts), nil
}

func (c commands) openUnusedSession(ctx context.Context) error {
	root := git.CheckoutAt(ctx, ".").Root
	if root == "" {
		return c.pickRepositorySession(ctx, "", createAndEnter)
	}
	occupied, err := worktreesWithSessions(ctx)
	if err != nil {
		return err
	}
	if occupied[root] {
		return c.pickRepositorySession(ctx, root, createAndEnter)
	}
	return c.worktreeSession(ctx, ".", createAndEnter)
}

const closeKey = "ctrl-x"

var errNoSessions = errors.New("my tmux: no other sessions found")

func (c commands) pickSession(ctx context.Context, sessions []session, words []string) error {
	if len(sessions) == 0 {
		return errNoSessions
	}
	if len(sessions) == 1 && len(words) == 0 {
		return enterWorktreeSession(ctx, sessions[0].id)
	}
	header, rows := list.Format(sessionTable{sessions, "", time.Now()})
	choices := make([]choice, len(sessions))
	for i := range sessions {
		choices[i] = choice{target: sessions[i].id + ":", path: sessions[i].directory(), row: rows[i]}
	}
	index, key, err := c.pickTarget(ctx, choices, words, "Session", "   Ctrl-X: close\n"+header, closeKey)
	if err != nil || index < 0 {
		return err
	}
	if key == closeKey {
		_, label, _ := strings.Cut(rows[index], " ")
		return confirmClose(ctx, []*session{&sessions[index]}, label+"\n")
	}
	return enterWorktreeSession(ctx, sessions[index].id)
}

type choice struct {
	target, path, row string
}

func (c commands) pickTarget(
	ctx context.Context, choices []choice, words []string, prompt, header string, keys ...string,
) (int, string, error) {
	rows := make([]string, len(choices))
	for i := range choices {
		rows[i] = choices[i].target + "\t" + choices[i].row
	}
	menu := picker.History(prompt, words)
	menu.Preview = picker.Pane(`printf '%s\n' "$(tmux capture-pane -p -t ` + picker.ID + `)"`)
	menu.Keys = slices.Concat(keys, []string{picker.CopyKey})
	menu.Header = "Enter: jump   Ctrl-V: preview   Ctrl-Y: copy path" + header
	result, err := c.pick.Choose(ctx, rows, menu)
	if err != nil {
		return -1, "", err
	}
	index := result.Indices[0]
	if result.Key == picker.CopyKey {
		return -1, "", desktop.Copy(ctx, strings.NewReader(choices[index].path))
	}
	return index, result.Key, nil
}
