package diagnostics

import (
	"cmp"
	"context"
	"encoding/json"
	"fmt"
	"os"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

func env(cmd *cobra.Command, _ []string) error {
	ctx := cmd.Context()
	row := func(name, value string) error {
		_, err := fmt.Printf("%-9s%s\n", name, value)
		return err
	}
	if err := row("mise", miseConfigs(ctx)); err != nil {
		return err
	}
	if err := row("Git", gitContext(ctx)); err != nil {
		return err
	}
	return row("Docker", dockerContext(ctx))
}

func dockerContext(ctx context.Context) string {
	if os.Getenv("DOCKER_HOST") != "" && os.Getenv("DOCKER_CONTEXT") == "" {
		return "DOCKER_HOST override"
	}
	return currentContext(ctx, "docker", "context", "show")
}

func miseConfigs(ctx context.Context) string {
	data, err := process.QuietOutput(ctx, "mise", "config", "ls", "--json")
	var configs []struct {
		Path string `json:"path"`
	}
	if err != nil || json.Unmarshal([]byte(data), &configs) != nil || configs == nil {
		return cli.UnavailableLabel
	}
	var paths []string
	for _, config := range configs {
		if config.Path != "" {
			paths = append(paths, config.Path)
		}
	}
	return cmp.Or(strings.Join(paths, ", "), "none")
}

func gitContext(ctx context.Context) string {
	if !process.HasCommand("git") {
		return cli.UnavailableLabel
	}
	root, err := git.QuietRootAt(ctx, ".")
	if err != nil {
		return "no worktree"
	}
	branch, err := git.QuietCurrentBranchAt(ctx, ".")
	if err != nil {
		branch = cli.UnavailableLabel
	} else if branch == "" {
		head, err := git.QuietShortHeadAt(ctx, ".")
		if err != nil || head == "" {
			head = cli.UnavailableLabel
		}
		branch = "detached " + head
	}
	return fmt.Sprintf("%s (%s)", root, branch)
}

func currentContext(ctx context.Context, name string, args ...string) string {
	value, err := process.QuietOutput(ctx, name, args...)
	if err != nil || value == "" {
		return cli.UnavailableLabel
	}
	return value
}
