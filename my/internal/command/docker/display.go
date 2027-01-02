package docker

import (
	"cmp"
	"context"
	"fmt"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
	"github.com/her0e1c1/dotfiles/my/internal/cli/list"
	"github.com/her0e1c1/dotfiles/my/internal/core/lines"
)

func projectDir(path, current string) string {
	if !filepath.IsAbs(path) {
		return ""
	}
	dir, err := filepath.EvalSymlinks(path)
	if err != nil {
		return ""
	}
	rel, err := filepath.Rel(dir, current)
	if err != nil || !filepath.IsLocal(rel) {
		return ""
	}
	return dir
}

func markProject(containers []container, cwd string) {
	current, err := filepath.EvalSymlinks(cwd)
	if err != nil {
		return
	}
	dirs := make(map[string]string)
	var nearest string
	for i := range containers {
		path := containers[i].directory
		if _, seen := dirs[path]; seen {
			continue
		}
		dirs[path] = projectDir(path, current)
		if len(dirs[path]) > len(nearest) {
			nearest = dirs[path]
		}
	}
	for i := range containers {
		containers[i].here = nearest != "" && dirs[containers[i].directory] == nearest
	}
	slices.SortStableFunc(containers, func(a, b container) int {
		if a.here == b.here {
			return 0
		}
		if a.here {
			return -1
		}
		return 1
	})
}

func (c *container) status() string {
	switch c.state {
	case running:
		return cmp.Or(c.health, c.state)
	case "exited", "restarting":
		return fmt.Sprintf("%s (%d)", c.state, c.exitCode)
	default:
		return c.state
	}
}

func (c *container) portSummary() string {
	return cmp.Or(strings.Join(portMappings(c.ports), ", "), "-")
}

func (c *container) hostWorkdir() string {
	for _, m := range c.mounts {
		if m.Type != "bind" || m.Source != m.Destination {
			continue
		}
		if rel, err := filepath.Rel(m.Source, c.workdir); err == nil && filepath.IsLocal(rel) {
			return c.workdir
		}
	}
	return ""
}

func tildePath(path string) string {
	home, err := os.UserHomeDir()
	if err == nil {
		if rel, err := filepath.Rel(home, path); err == nil && filepath.IsLocal(rel) {
			return filepath.Join("~", rel)
		}
	}
	return cmp.Or(path, "-")
}

func currentBranch(ctx context.Context, path string) string {
	if !filepath.IsAbs(path) {
		return "-"
	}
	branch, err := git.QuietCurrentBranchAt(ctx, path)
	if err != nil {
		return "-"
	}
	return cmp.Or(branch, "(detached)")
}

func projectBranches(ctx context.Context, containers []container) (map[string]string, error) {
	dirs := make([]string, len(containers))
	for i := range containers {
		dirs[i] = containers[i].directory
	}
	dirs = lines.Unique(dirs)
	branches, err := git.ReadInOrder(ctx, dirs, func(dir string) (string, error) {
		return currentBranch(ctx, dir), nil
	})
	if err != nil {
		return nil, err
	}
	result := map[string]string{"": "-"}
	for i, dir := range dirs {
		result[dir] = branches[i]
	}
	return result, nil
}

type containerTable struct {
	containers []container
	branches   map[string]string
}

func newContainerTable(ctx context.Context, containers []container) (containerTable, error) {
	branches, err := projectBranches(ctx, containers)
	return containerTable{containers, branches}, err
}

func (containerTable) Header() []string {
	return []string{list.Mark(false, "PROJECT/SERVICE"), "PORTS", "STATUS", "BRANCH", "CONTAINER", "PWD"}
}

func (t containerTable) Rows() [][]string {
	rows := make([][]string, len(t.containers))
	for i := range t.containers {
		c := &t.containers[i]
		rows[i] = []string{
			list.Mark(c.here, cmp.Or(c.service, "-")),
			c.portSummary(), c.status(), t.branches[c.directory], c.name, tildePath(cmp.Or(c.directory, c.hostWorkdir())),
		}
	}
	return rows
}

func (c *container) uptime(now time.Time) string {
	start, err := time.Parse(time.RFC3339, c.started)
	if err != nil || start.IsZero() || start.After(now) || c.state != running {
		return "-"
	}
	return now.Sub(start).Truncate(time.Second).String()
}

func (c *container) info(ctx context.Context) error {
	details := []string{
		"Container  " + c.name,
		"ID         " + c.id,
		"Service    " + cmp.Or(c.service, "-"),
		"Image      " + c.image,
		"Status     " + c.status(),
		"Uptime     " + c.uptime(time.Now()),
		"Ports      " + c.portSummary(),
	}
	if c.directory != "" {
		details = append(details, fmt.Sprintf("Project    %q", c.directory), "Branch     "+currentBranch(ctx, c.directory))
	}
	for _, mount := range c.mounts {
		mode := "ro"
		if mount.RW {
			mode = "rw"
		}
		details = append(details, fmt.Sprintf("Mount      %s %q → %q (%s)",
			mount.Type, cmp.Or(mount.Name, mount.Source), mount.Destination, mode))
	}
	_, err := fmt.Println(strings.Join(details, "\n"))
	return err
}
