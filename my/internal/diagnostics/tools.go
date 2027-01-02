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
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/tmux"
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
	for _, tool := range data {
		if _, err := fmt.Printf("%-14s%s  %s\n", tool.Name, safeText(tool.Version), safeText(tool.Path)); err != nil {
			return err
		}
	}
	return nil
}

func (o *options) tools(cmd *cobra.Command, args []string) error {
	if len(args) == 0 {
		args = cmd.ValidArgs
	}
	data := versions(cmd.Context(), args)
	if o.json {
		return writeJSON(data)
	}
	return data.render()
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
	output, err := process.QuietCommand(ctx, name, arg).CombinedOutput()
	if err != nil {
		return cli.UnavailableLabel
	}
	text := strings.TrimSpace(string(output))
	if name == "lsof" {
		_, text, _ = strings.Cut(text, "revision:")
	}
	line, _, _ := strings.Cut(strings.TrimSpace(text), "\n")
	if line == "" {
		return cli.UnavailableLabel
	}
	return line
}
