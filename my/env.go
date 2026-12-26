package main

import (
	"cmp"
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"
	"regexp"
	"strings"
)

func env(args []string) error {
	if len(args) != 0 {
		return usage("Usage: my env")
	}
	row := func(name, value string) { fmt.Printf("%-9s%s\n", name, value) }
	row("mise", miseConfigs())
	row("Git", gitContext())
	// An explicit context takes precedence over a host URI, which may contain credentials.
	if os.Getenv("DOCKER_HOST") != "" && os.Getenv("DOCKER_CONTEXT") == "" {
		row("Docker", "DOCKER_HOST override")
	} else {
		row("Docker", currentContext("docker", "context", "show"))
	}
	gcp, kubectl := cloudContext()
	row("GCP", gcp)
	row("kubectl", kubectl)
	return nil
}

func miseConfigs() string {
	// The tabular output truncates paths and can include tool settings.
	data, err := quietOutput("mise", "config", "ls", "--json")
	var configs []struct{ Path string }
	if err != nil || json.Unmarshal([]byte(data), &configs) != nil || configs == nil {
		return "unavailable"
	}
	var paths []string
	for _, config := range configs {
		if config.Path != "" {
			paths = append(paths, config.Path)
		}
	}
	return cmp.Or(strings.Join(paths, ", "), "none")
}

func gitContext() string {
	if !hasCommand("git") {
		return "unavailable"
	}
	root, err := quietOutput("git", "rev-parse", "--show-toplevel")
	if err != nil {
		return "no worktree"
	}
	branch, err := quietOutput("git", "branch", "--show-current")
	if err != nil {
		branch = "unavailable"
	} else if branch == "" {
		head, _ := quietOutput("git", "rev-parse", "--short", "HEAD")
		branch = "detached " + head
	}
	return fmt.Sprintf("%s (%s)", root, branch)
}

func currentContext(name string, args ...string) string {
	context, err := quietOutput(name, args...)
	if err != nil || context == "" {
		return "unavailable"
	}
	return context
}

var targetName = regexp.MustCompile(`^[a-z0-9][a-z0-9_-]*$`)
var projectLine = regexp.MustCompile(`^[[:space:]]*(?:export[[:space:]]+)?GOOGLE_CLOUD_PROJECT[[:space:]]*=[[:space:]]*["']*([^"'[:space:]]*)`)

// Target files can contain passwords. Read only the two display fields, without evaluating shell code.
func targetSettings(path string) (environment, project string) {
	data, err := os.ReadFile(path)
	if err != nil {
		return "", ""
	}
	for _, line := range strings.Split(string(data), "\n") {
		if value, ok := strings.CutPrefix(line, "ENVIRONMENT="); ok {
			environment = value
		} else if match := projectLine.FindStringSubmatch(line); match != nil {
			project = match[1]
		}
	}
	switch environment {
	case "", "dev", "stg", "staging", "pro", "prd", "prod", "production":
	default:
		environment = "unknown"
	}
	return environment, project
}

func cloudContext() (string, string) {
	target := os.Getenv("GCP_TARGET")
	gcp := "target=" + cmp.Or(target, "none")
	var environment, project string
	if target != "" {
		if !targetName.MatchString(target) {
			return "invalid target", "blocked (invalid target)"
		}
		path := filepath.Join(os.Getenv("HOME"), ".config/gcp", target+".env")
		if info, err := os.Stat(path); err != nil || !info.Mode().IsRegular() {
			return target + " (missing target file)", "blocked (missing target file)"
		}
		environment, project = targetSettings(path)
		if environment != "" {
			gcp += " env=" + environment
		}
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

	// The launcher consumes stdin and uses a per-target kubeconfig in Docker.
	switch {
	case os.Getenv("KUBECONFIG") != "":
		return gcp, "blocked (KUBECONFIG set)"
	case target == "":
		return gcp, "no target"
	case project == "":
		return gcp, "blocked (project unset)"
	default:
		return gcp, currentContext("kubectl", "config", "current-context")
	}
}
