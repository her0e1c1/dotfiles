package docker

import (
	"cmp"
	"context"
	"path/filepath"
	"slices"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
	"github.com/samber/lo"
)

type Selection struct {
	ID, Name, Directory string
	TargetPorts         []tcp.Port
}

func ChooseRunning(ctx context.Context, pick fzf.Picker, query, excludeName, root string) (Selection, error) {
	containers, err := loadContainers(ctx, process.Output, false)
	if err != nil {
		return Selection{}, err
	}
	containers = slices.DeleteFunc(containers, func(c container) bool { return c.name == excludeName })
	if root != "" {
		containers = inProject(ctx, containers, root)
	}
	var opts options
	opts.pick = pick
	choices, err := opts.selectMatches(ctx, containers, chooseAction, query, true)
	if err != nil || len(choices) == 0 {
		return Selection{}, err
	}
	c := &choices[0]
	ports := lo.Map(c.ports, func(p port, _ int) tcp.Port { return p.Target })
	return Selection{ID: c.id, Name: c.name, Directory: c.directory, TargetPorts: ports}, nil
}

func inProject(ctx context.Context, containers []container, root string) []container {
	local := map[string]bool{root: true}
	return slices.DeleteFunc(containers, func(c container) bool {
		dir := c.directory
		if !filepath.IsAbs(dir) {
			return true
		}
		if _, seen := local[dir]; !seen {
			local[dir] = cmp.Or(git.CheckoutAt(ctx, dir).Root, filepath.Clean(dir)) == root
		}
		return !local[dir]
	})
}
