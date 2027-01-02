package info

import (
	"cmp"
	"context"
	"fmt"
	"iter"
	"os"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/docker"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/mise"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/tmux"
	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/spf13/cobra"
)

func (o *options) env(cmd *cobra.Command, _ []string) error {
	ctx := cmd.Context()
	if o.json {
		return writeJSON(environment(ctx))
	}
	for name, value := range envRows(ctx) {
		if _, err := fmt.Printf("%-9s%s\n", name, safeText(value)); err != nil {
			return err
		}
	}
	return nil
}

func envRows(ctx context.Context) iter.Seq2[string, string] {
	return func(yield func(string, string) bool) {
		if !yield("mise", cmp.Or(mise.Configs(ctx), cli.UnavailableLabel)) ||
			!yield("Git", gitContext(ctx)) || !yield("Docker", dockerContext(ctx)) {
			return
		}
		if !yield("tmux", sessionName(ctx)) || !yield("Proxy", proxyStatus()) {
			return
		}
		yield("Shell", cmp.Or(os.Getenv("SHELL"), cli.UnavailableLabel))
	}
}

func environment(ctx context.Context) fields {
	data := fields{}
	for name, value := range envRows(ctx) {
		data[strings.ToLower(name)] = value
	}
	return data
}

func sessionName(ctx context.Context) string {
	name, err := tmux.SessionName(ctx)
	if err != nil {
		return cli.UnavailableLabel
	}
	return name
}

func proxyStatus() string {
	for _, name := range []string{"HTTP_PROXY", "HTTPS_PROXY", "ALL_PROXY"} {
		if os.Getenv(name) != "" || os.Getenv(strings.ToLower(name)) != "" {
			return "configured"
		}
	}
	return "none"
}

func dockerContext(ctx context.Context) string {
	if os.Getenv("DOCKER_HOST") != "" && os.Getenv("DOCKER_CONTEXT") == "" {
		return "DOCKER_HOST override"
	}
	return contextValue(docker.ContextName(ctx))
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

func contextValue(value string, err error) string {
	if err != nil || value == "" {
		return cli.UnavailableLabel
	}
	return value
}
