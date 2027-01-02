package tmux

import (
	"cmp"
	"context"
	"errors"
	"slices"
	"strings"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/tmux"
	"github.com/her0e1c1/dotfiles/my/internal/util/list"
	"github.com/samber/lo"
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
	paths = lo.Uniq(lo.Compact(paths))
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

func (c commands) jumpToSession(ctx context.Context, scope scopeFilter, all bool, words []string) error {
	sessions, err := readSessions(ctx)
	if err != nil {
		return err
	}
	if len(sessions) > 0 || scope.scoped() {
		sessions, err = visibleSessions(ctx, sessions, scope, all)
		if err != nil {
			return err
		}
	}
	return c.pickSession(ctx, sessions, words)
}

func visibleSessions(ctx context.Context, sessions []session, scope scopeFilter, all bool) ([]session, error) {
	current, err := tmux.CurrentSession(ctx)
	if err != nil {
		return nil, err
	}
	var checkouts map[string]git.Checkout
	if scope.scoped() || !all {
		paths := lo.Map(sessions, func(s session, _ int) string { return s.directory() })
		checkouts, err = scope.checkouts(ctx, paths, all)
		if err != nil {
			return nil, err
		}
	}
	return otherSessions(sessions, current, checkouts), nil
}

func (c commands) openUnusedSession(ctx context.Context) error {
	root := git.CheckoutAt(ctx, ".").Root
	if root == "" {
		return c.pickRepositorySession(ctx, "", createOrReuse)
	}
	occupied, err := worktreesWithSessions(ctx)
	if err != nil {
		return err
	}
	if occupied[root] {
		return c.pickRepositorySession(ctx, root, createOrReuse)
	}
	return c.worktreeSession(ctx, ".", createOrReuse)
}

const closeKey fzf.KeyName = "ctrl-x"

var errNoSessions = errors.New("my tmux: no other sessions found")

func (c commands) pickSession(ctx context.Context, sessions []session, words []string) error {
	if len(sessions) == 0 {
		return errNoSessions
	}
	if len(sessions) == 1 && len(words) == 0 {
		return enterWorktreeSession(ctx, sessions[0].id)
	}
	header, rows := list.Format(sessionTable{sessions, "", time.Now()})
	choices := lo.Map(sessions, func(s session, i int) choice {
		return choice{target: s.id + ":", path: s.directory(), row: rows[i]}
	})
	index, key, err := c.pickTarget(ctx, choices, words, "Session", header, fzf.Bind(closeKey, "close"))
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
	ctx context.Context, choices []choice, words []string, prompt, header string, keys ...fzf.Key,
) (int, fzf.KeyName, error) {
	rows := lo.Map(choices, func(c choice, _ int) string { return c.target + "\t" + c.row })
	menu := fzf.History(prompt, "jump", words)
	menu.Preview = fzf.Pane(tmux.PanePreview(fzf.ID))
	menu.Keys, menu.Copy, menu.Caption = keys, "path", header
	result, err := c.pick.Choose(ctx, rows, menu)
	if err != nil {
		return -1, "", err
	}
	index := result.Indices[0]
	if result.Key == fzf.CopyKey {
		return -1, "", desktop.Copy(ctx, strings.NewReader(choices[index].path))
	}
	return index, result.Key, nil
}
