package info

import (
	"cmp"
	"context"
	"fmt"
	"os/exec"
	"slices"
	"strings"
	"sync"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/system"
	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/spf13/cobra"
)

func toolNames() []string {
	deps := dependencies()
	names := make([]string, 0, len(deps))
	for _, tool := range deps {
		names = append(names, tool.name)
	}
	names = append(names, "go", "mise", "node", "python", "python3")
	slices.Sort(names)
	return names
}

type toolVersion struct {
	Name    string `json:"name"`
	Path    string `json:"path"`
	Version string `json:"version"`
}

type toolVersions []toolVersion

func versions(ctx context.Context, names []string) toolVersions {
	const timeout = 3 * time.Second
	ctx, cancel := context.WithTimeout(ctx, timeout)
	defer cancel()
	results := make(toolVersions, len(names))
	var wg sync.WaitGroup
	for i, name := range names {
		wg.Go(func() {
			path, err := exec.LookPath(name)
			version := cli.UnavailableLabel
			if err == nil {
				version = cmp.Or(system.Version(ctx, name), cli.UnavailableLabel)
			} else {
				path = cli.UnavailableLabel
			}
			results[i] = toolVersion{name, path, version}
		})
	}
	wg.Wait()
	return results
}

func (data toolVersions) render() error {
	rows := make([][]string, len(data))
	for i, tool := range data {
		rows[i] = []string{tool.Name, tool.Version, tool.Path}
	}
	return printAligned(rows)
}

func toolsCommand(o *options) *cobra.Command {
	names := toolNames()
	return &cobra.Command{
		Use: "tools [TOOL...]", Short: "Show paths and versions of known tools",
		Args: func(_ *cobra.Command, args []string) error {
			for _, arg := range args {
				if !slices.Contains(names, arg) {
					return fmt.Errorf("unknown tool %q", arg)
				}
			}
			return nil
		},
		ValidArgsFunction: func(_ *cobra.Command, _ []string, prefix string) ([]string, cobra.ShellCompDirective) {
			matches := slices.DeleteFunc(slices.Clone(names), func(name string) bool { return !strings.HasPrefix(name, prefix) })
			return matches, cobra.ShellCompDirectiveNoFileComp
		},
		RunE: func(cmd *cobra.Command, args []string) error {
			if len(args) == 0 {
				args = names
			}
			data := versions(cmd.Context(), args)
			if o.json {
				return writeJSON(data)
			}
			return data.render()
		},
	}
}
