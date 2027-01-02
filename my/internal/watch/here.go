package watch

import (
	"context"
	"errors"
	"fmt"
	"maps"
	"slices"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/docker"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/port"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/tmux"
	"github.com/her0e1c1/dotfiles/my/internal/traefik"
)

type row struct {
	key, text string
	action    func(context.Context) error
}

func (v *view) ports(ctx context.Context, root string) ([]row, error) {
	list, err := port.ProjectListeners(ctx, root)
	rows := make([]row, 0, len(list))
	for _, l := range list {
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
	list, err := docker.ProjectContainers(ctx, v.pick, v.sh, root)
	rows := make([]row, 0, len(list))
	for _, c := range list {
		rows = append(rows, row{key: c.Name, text: c.Name + "  " + c.Status + "  " + c.Ports, action: c.Actions})
	}
	return rows, err
}

func (v *view) routes(_ context.Context, root string) ([]row, error) {
	list, err := traefik.RegisteredRoutes(root)
	rows := make([]row, 0, len(list))
	for _, host := range slices.Sorted(maps.Keys(list)) {
		rows = append(rows, row{
			key: host, text: host + " → " + list[host],
			action: func(ctx context.Context) error { return traefik.OpenRegistered(ctx, v.pick, host) },
		})
	}
	return rows, err
}

func session(ctx context.Context, root string) ([]row, error) {
	list, err := tmux.WorktreeSessions(ctx)
	s, ok := list[root]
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
			items[i].text = fmt.Sprintf("%-8s %s", s.name, items[i].text)
		}
		return items, nil
	})
	return slices.Concat(groups...), err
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
