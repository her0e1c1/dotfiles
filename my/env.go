package main

import (
	"cmp"
	"context"
	"encoding/json"
	"fmt"
	"os"
	"strings"

	"github.com/spf13/cobra"
)

const unavailableLabel = "unavailable"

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
	data, err := quietOutput(ctx, "mise", "config", "ls", "--json")
	var configs []struct {
		Path string `json:"path"`
	}
	if err != nil || json.Unmarshal([]byte(data), &configs) != nil || configs == nil {
		return unavailableLabel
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
	if !hasCommand("git") {
		return unavailableLabel
	}
	root, err := quietOutput(ctx, "git", "rev-parse", "--show-toplevel")
	if err != nil {
		return "no worktree"
	}
	branch, err := quietOutput(ctx, "git", "branch", "--show-current")
	if err != nil {
		branch = unavailableLabel
	} else if branch == "" {
		branch = "detached " + currentContext(ctx, "git", "rev-parse", "--short", "HEAD")
	}
	return fmt.Sprintf("%s (%s)", root, branch)
}

func currentContext(ctx context.Context, name string, args ...string) string {
	value, err := quietOutput(ctx, name, args...)
	if err != nil || value == "" {
		return unavailableLabel
	}
	return value
}

func cloudContext(ctx context.Context) (string, string) {
	target := os.Getenv("GCP_TARGET")
	gcp := "target=" + cmp.Or(target, "none")
	override := os.Getenv("CLOUDSDK_CORE_PROJECT")
	config := os.Getenv("CLOUDSDK_ACTIVE_CONFIG_NAME")
	switch {
	case override != "":
		gcp += " project=" + override + " (CLOUDSDK_CORE_PROJECT)"
	case target == "" && config != "":
		gcp += " config=" + config
	case target == "":
		gcp += " project=none"
	}
	return gcp, kubectlContext(ctx, target)
}

func kubectlContext(ctx context.Context, target string) string {
	switch {
	case os.Getenv("KUBECONFIG") != "":
		return "blocked (KUBECONFIG set)"
	case target == "":
		return "no target"
	default:
		return currentContext(ctx, "kubectl", "config", "current-context")
	}
}
