package port

import (
	"cmp"
	"context"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/lsof"
	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"github.com/samber/lo"
)

func ProjectListeners(ctx context.Context, root string) ([]lsof.Listener, error) {
	items, err := lsof.Listeners(ctx, process.QuietOutput)
	if err != nil || len(items) == 0 {
		return nil, err
	}
	ids := lo.Map(items, func(item lsof.Listener, _ int) string { return item.PID })
	data, err := lsof.Directories(ctx, strings.Join(slices.Compact(ids), ","))
	if err != nil {
		return nil, err
	}
	paths := lsof.Paths(data)
	items = slices.DeleteFunc(items, func(item lsof.Listener) bool {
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
	slices.SortFunc(items, func(a, b lsof.Listener) int {
		return cmp.Or(cmp.Compare(a.Number, b.Number), cmp.Compare(a.PID, b.PID))
	})
	return slices.Compact(items), nil
}
