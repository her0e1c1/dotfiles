package diagnostics

import (
	"context"
	"fmt"
	"os/exec"
	"slices"
	"strings"
	"sync"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/navigation/tmux"
	"github.com/her0e1c1/dotfiles/my/internal/process"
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
				version = readVersion(ctx, name)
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

func readVersion(ctx context.Context, name string) string {
	arg := "--version"
	switch name {
	case "go":
		arg = "version"
	case "tmux":
		return tmux.Version(ctx)
	case "ssh":
		arg = "-V"
	case "lsof":
		arg = "-v"
	}
	cmd := process.QuietCommand(ctx, name, arg)
	var stderr strings.Builder
	cmd.Stderr = &stderr
	output, err := cmd.Output()
	if err != nil {
		return cli.UnavailableLabel
	}
	text := strings.TrimSpace(string(output))
	if text == "" {
		text = strings.TrimSpace(stderr.String())
	}
	if name == "lsof" {
		_, text, _ = strings.Cut(text, "revision:")
	}
	line, _, _ := strings.Cut(strings.TrimSpace(text), "\n")
	if line == "" {
		return cli.UnavailableLabel
	}
	return line
}
