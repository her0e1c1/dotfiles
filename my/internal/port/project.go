package port

import (
	"cmp"
	"context"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/process"
)

func ProjectListeners(ctx context.Context, root string) ([]Listener, error) {
	items, err := listeners(ctx, process.QuietOutput)
	if err != nil || len(items) == 0 {
		return nil, err
	}
	var ids []string
	for _, item := range items {
		ids = append(ids, item.PID)
	}
	data, err := process.QuietOutput(ctx, "lsof", "-a", "-p", strings.Join(slices.Compact(ids), ","), "-d", "cwd", "-Fpn0")
	if err != nil {
		return nil, err
	}
	paths := listenerPaths(data)
	items = slices.DeleteFunc(items, func(item Listener) bool {
		path := paths[item.PID]
		if path == root {
			return false
		}
		if !strings.HasPrefix(path, root+"/") {
			return true
		}
		dir, err := git.QuietRootAt(ctx, path)
		return err != nil || dir != root
	})
	slices.SortFunc(items, func(a, b Listener) int {
		return cmp.Or(cmp.Compare(a.Number, b.Number), cmp.Compare(a.PID, b.PID))
	})
	return slices.Compact(items), nil
}

func listenerPaths(data string) map[string]string {
	paths := make(map[string]string)
	var pid string
	for field := range strings.SplitSeq(data, "\x00") {
		field = strings.TrimPrefix(field, "\n")
		if strings.HasPrefix(field, "p") {
			pid = field[1:]
		}
		if strings.HasPrefix(field, "n/") {
			paths[pid] = field[1:]
		}
	}
	return paths
}
