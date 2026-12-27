package main

import (
	"context"
	"errors"
	"fmt"
	"maps"
	"os"
	"regexp"
	"slices"
	"strings"
)

type buildPreset struct {
	Trigger       string            `toml:"trigger"`
	Branch        string            `toml:"branch"`
	Tag           string            `toml:"tag"`
	SHA           string            `toml:"sha"`
	Substitutions map[string]string `toml:"substitutions"`
}

var (
	buildName       = regexp.MustCompile(`^[a-zA-Z0-9][a-zA-Z0-9_-]*$`)
	substitutionKey = regexp.MustCompile(`^(_[A-Z0-9_]+|REPO_NAME|BRANCH_NAME|TAG_NAME|REVISION_ID|COMMIT_SHA|SHORT_SHA)$`)
)

func buildSubstitutions(values map[string]string) (string, error) {
	pairs := make([]string, 0, len(values))
	for _, key := range slices.Sorted(maps.Keys(values)) {
		if !substitutionKey.MatchString(key) {
			return "", fmt.Errorf("invalid Cloud Build substitution key %q", key)
		}
		pairs = append(pairs, key+"="+values[key])
	}
	joined := strings.Join(pairs, "\n")
	if !strings.Contains(joined, ",") {
		return strings.Join(pairs, ","), nil
	}
	delimiter := "|"
	for strings.Contains(joined, delimiter) {
		delimiter = ":" + delimiter
	}
	return "^" + delimiter + "^" + strings.Join(pairs, delimiter), nil
}

func (preset buildPreset) arguments(branch string) ([]string, error) {
	if !buildName.MatchString(preset.Trigger) {
		return nil, errors.New("set trigger to a Cloud Build trigger name or ID in this project")
	}
	var flags []string
	if preset.Branch != "" {
		flags = append(flags, "--branch="+preset.Branch)
	}
	if preset.Tag != "" {
		flags = append(flags, "--tag="+preset.Tag)
	}
	if preset.SHA != "" {
		flags = append(flags, "--sha="+preset.SHA)
	}
	if len(flags) > 1 {
		return nil, errors.New("set only one of branch, tag or sha")
	}
	if branch != "" {
		flags = []string{"--branch=" + branch}
	}
	if len(preset.Substitutions) > 0 {
		value, err := buildSubstitutions(preset.Substitutions)
		if err != nil {
			return nil, err
		}
		flags = append(flags, "--substitutions="+value)
	}
	return flags, nil
}

func pickBuild(ctx context.Context, target *gcpTarget) (string, error) {
	if len(target.CB) == 0 {
		return "", errors.New("no Cloud Build presets. Add [cb.api] with trigger = \"deploy-api\" using gcp edit-target")
	}
	names := slices.Sorted(maps.Keys(target.CB))
	selected, err := fzf(ctx, names, "\n", "--no-multi", "--prompt", "Cloud Build ("+target.Project+") > ")
	if err != nil {
		return "", err
	}
	return selected[0], nil
}

func (t *gcpTarget) checkBuildTarget() error {
	if t.Project == "" || t.Location == "" {
		return errors.New("set project and location with gcp edit-target")
	}
	if override := os.Getenv("CLOUDSDK_CORE_PROJECT"); override != "" && override != t.Project {
		return errors.New("unset CLOUDSDK_CORE_PROJECT to run a Cloud Build preset for this target")
	}
	return nil
}

func runCloudBuild(ctx context.Context, target *gcpTarget, args []string) error {
	const argCount = 3
	if len(args) != argCount {
		return errors.New("usage: gcp cb trigger [preset] [--branch <branch>] [--dry-run]")
	}
	if err := target.checkBuildTarget(); err != nil {
		return err
	}
	name, branch, dryRun := args[0], args[1], args[2]
	if name == "" {
		selected, err := pickBuild(ctx, target)
		if err != nil {
			return err
		}
		name = selected
	}
	preset, ok := target.CB[name]
	if !ok {
		return fmt.Errorf("unknown Cloud Build preset %q. Add it with gcp edit-target", name)
	}
	flags, err := preset.arguments(branch)
	if err != nil {
		return fmt.Errorf("cb.%s: %w", name, err)
	}
	if dryRun == "true" {
		words := []string{"gcloud builds triggers run", preset.Trigger}
		scope := []string{"--project=" + target.Project, "--region=" + target.Location}
		for _, flag := range append(scope, flags...) {
			words = append(words, shellQuote(flag))
		}
		_, err = fmt.Println(strings.Join(words, " "))
		return err
	}
	trigger := []string{"bash", "scripts/cloudbuild/trigger.sh", preset.Trigger, target.Project, target.Location}
	return run(ctx, "./run.sh", slices.Concat(trigger, flags)...)
}
