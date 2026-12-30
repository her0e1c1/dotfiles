package diagnostics

import (
	"cmp"
	"context"
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"
	"regexp"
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
	if err := row("Docker", dockerContext(ctx)); err != nil {
		return err
	}
	gcp, kubectl := cloudContext(ctx)
	if err := row("GCP", gcp); err != nil {
		return err
	}
	return row("kubectl", kubectl)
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
	branch, err := process.QuietOutput(ctx, "git", "branch", "--show-current")
	if err != nil {
		branch = cli.UnavailableLabel
	} else if branch == "" {
		branch = "detached " + currentContext(ctx, "git", "rev-parse", "--short", "HEAD")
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

var (
	targetName  = regexp.MustCompile(`^[a-z0-9][a-z0-9_-]*$`)
	projectLine = regexp.MustCompile(`^[[:space:]]*(?:export[[:space:]]+)?` +
		`GOOGLE_CLOUD_PROJECT[[:space:]]*=[[:space:]]*["']*([^"'[:space:]]*)`)
)

func targetProject(path string) string {
	data, err := os.ReadFile(path)
	if err != nil {
		return ""
	}
	var project string
	for line := range strings.SplitSeq(string(data), "\n") {
		if match := projectLine.FindStringSubmatch(line); match != nil {
			project = match[1]
		}
	}
	return project
}

func cloudContext(ctx context.Context) (string, string) {
	target := os.Getenv("GCP_TARGET")
	gcp := "target=" + cmp.Or(target, "none")
	var project string
	if target != "" {
		if !targetName.MatchString(target) {
			return "invalid target", "blocked (invalid target)"
		}
		path := filepath.Join(os.Getenv("HOME"), ".config", "gcp", target+".env")
		if info, err := os.Stat(path); err != nil || !info.Mode().IsRegular() {
			return target + " (missing target file)", "blocked (missing target file)"
		}
		project = targetProject(path)
	}
	override := os.Getenv("CLOUDSDK_CORE_PROJECT")
	config := os.Getenv("CLOUDSDK_ACTIVE_CONFIG_NAME")
	switch {
	case override != "":
		project = override
		gcp += " project=" + project + " (CLOUDSDK_CORE_PROJECT)"
	case target != "":
		gcp += " project=" + cmp.Or(project, "unset")
	case config != "":
		gcp += " config=" + config
	default:
		gcp += " project=none"
	}
	return gcp, kubectlContext(ctx, target, project)
}

func kubectlContext(ctx context.Context, target, project string) string {
	switch {
	case os.Getenv("KUBECONFIG") != "":
		return "blocked (KUBECONFIG set)"
	case target == "":
		return "no target"
	case project == "":
		return "blocked (project unset)"
	default:
		return currentContext(ctx, "kubectl", "config", "current-context")
	}
}
