package watch

import (
	"context"
	"errors"
	"fmt"
	"maps"
	"slices"
	"strings"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/list"

	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/navigation/tmux"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/services/docker"
	"github.com/her0e1c1/dotfiles/my/internal/services/port"
	"github.com/her0e1c1/dotfiles/my/internal/services/traefik"
)

type row struct {
	key, text string
	action    func(context.Context) error
}

func (v *view) ports(ctx context.Context, root string) ([]row, error) {
	found, err := port.ProjectListeners(ctx, root)
	rows := make([]row, 0, len(found))
	for _, l := range found {
		rows = append(rows, row{
			key: l.Number + "/" + l.PID, text: fmt.Sprintf("%s  %s  PID %s", l.Number, l.Command, l.PID),
			action: func(ctx context.Context) error {
				screen := port.Screen{Pick: v.pick, Shell: v.sh, Routes: traefik.ActiveRoutes, All: false}
				return screen.Show(ctx, l.Number)
			},
		})
	}
	return rows, err
}

func (v *view) containers(ctx context.Context, root string) ([]row, error) {
	found, err := docker.ProjectContainers(ctx, v.pick, v.sh, root)
	rows := make([]row, 0, len(found))
	for _, c := range found {
		rows = append(rows, row{key: c.Name, text: c.Name + "  " + c.Status + "  " + c.Ports, action: c.Actions})
	}
	return rows, err
}

func (v *view) routes(_ context.Context, root string) ([]row, error) {
	found, err := traefik.RegisteredRoutes(root)
	rows := make([]row, 0, len(found))
	for _, host := range slices.Sorted(maps.Keys(found)) {
		rows = append(rows, row{
			key: host, text: host + " → " + found[host],
			action: func(ctx context.Context) error { return traefik.OpenRegistered(ctx, v.pick, host) },
		})
	}
	return rows, err
}

func session(ctx context.Context, root string) ([]row, error) {
	found, err := tmux.WorktreeSessions(ctx)
	s, ok := found[root]
	if !ok {
		return nil, err
	}
	return []row{{key: root, text: s.Status + "  " + s.Commands, action: s.Enter}}, nil
}

func (v *view) hereRows(ctx context.Context, tree git.Worktree) ([]row, error) {
	type section struct {
		name string
		read func(context.Context, string) ([]row, error)
	}
	sections := []section{
		{"GIT", func(ctx context.Context, root string) ([]row, error) {
			item := v.gitRow(ctx, tree, root)
			item.action = func(ctx context.Context) error { return process.Run(ctx, "git", "status", "-sb") }
			return []row{item}, nil
		}},
		{"PORTS", v.ports},
		{"DOCKER", v.containers},
		{"TRAEFIK", v.routes},
		{"TMUX", session},
	}
	groups, err := git.ReadInOrder(ctx, sections, func(s section) ([]row, error) {
		const timeout = 3 * time.Second
		lookup, cancel := context.WithTimeout(ctx, timeout)
		defer cancel()
		items, err := s.read(lookup, tree.Path)
		if err != nil {
			items = []row{{key: "", text: unavailable, action: nil}}
		}
		if len(items) == 0 {
			items = []row{{key: "", text: "-", action: nil}}
		}
		for i := range items {
			items[i].key = s.name + "\x00" + items[i].key
		}
		return items, nil
	})
	rows := slices.Concat(groups...)
	cells := make([][]string, len(rows))
	for i := range rows {
		name, _, _ := strings.Cut(rows[i].key, "\x00")
		cells[i] = []string{name, rows[i].text}
	}
	for i, line := range list.Align(cells) {
		rows[i].text = line
	}
	return rows, err
}

func (v *view) snapshot(ctx context.Context) ([]row, error) {
	root, err := git.Root(ctx)
	if err != nil {
		return nil, err
	}
	trees, err := git.ReadWorktrees(ctx)
	if err != nil {
		return nil, err
	}
	if !v.here {
		return v.worktrees(ctx, trees, root)
	}
	for _, tree := range trees {
		if tree.Path == root {
			return v.hereRows(ctx, tree)
		}
	}
	return nil, errors.New("my watch: current worktree unavailable")
}
