package main

import (
	"encoding/json"
	"path/filepath"
	"slices"
	"strings"
	"testing"
)

func TestTraefikDockerHere(t *testing.T) {
	parent := setupCLI(t)
	stubPicker(t)
	t.Setenv("GIT_CEILING_DIRECTORIES", parent)
	main := filepath.Join(parent, "shop")
	pr := filepath.Join(main, ".worktrees", "pr-123")
	compose := filepath.Join(pr, "server")
	gitRun(t, "init", "-q", "-b", "main", main)
	gitRun(t, "-C", main, "commit", "-qm", "init", "--allow-empty")
	gitRun(t, "-C", main, "worktree", "add", "-q", "--detach", pr)
	mkdir(t, compose)
	containers := []dockerContainer{
		{name: "web-main", state: dockerRunning, directory: main},
		{name: "web-pr", state: dockerRunning, directory: compose},
		{name: "web-standalone", state: dockerRunning},
		{name: "web-project", state: dockerRunning, directory: parent},
	}
	for dir, want := range map[string]string{main: "web-main", pr: "web-pr", parent: "web-project"} {
		t.Chdir(dir)
		got, err := selectTraefikContainers(t.Context(), slices.Clone(containers), "web", true)
		if err != nil || len(got) != 1 || got[0].name != want {
			t.Errorf("from %s: %v, %v, want %s", dir, got, err, want)
		}
	}
}

func TestTraefikDockerRequiresSelectionWithoutQuery(t *testing.T) {
	setupCLI(t)
	stubPicker(t)
	containers := []dockerContainer{{name: "web", state: dockerRunning}}
	got, err := selectTraefikContainers(t.Context(), containers, "", false)
	if err != nil || len(got) != 0 {
		t.Errorf("cancelled selection: %v, %v", got, err)
	}
}

func TestTraefikRunArgs(t *testing.T) {
	for system, gateway := range map[string]bool{"Docker Desktop": false, "Debian GNU/Linux": true} {
		args := traefikRunArgs("/config directory", "9876", system)
		if slices.Contains(args, "--add-host=host.docker.internal:host-gateway") != gateway {
			t.Errorf("wrong host gateway for %s: %q", system, args)
		}
		for _, want := range []string{
			"127.0.0.1:9876:80", "/config directory:/etc/traefik/dynamic:ro",
			"traefik:v3", "--providers.file.directory=/etc/traefik/dynamic", "--providers.file.watch=true",
		} {
			if !slices.Contains(args, want) {
				t.Errorf("missing %q in %q", want, args)
			}
		}
		for _, avoid := range []string{"docker.sock", "--providers.docker", "--api"} {
			if strings.Contains(strings.Join(args, " "), avoid) {
				t.Errorf("unexpected %q in %q", avoid, args)
			}
		}
	}
}

func TestTraefikPorts(t *testing.T) {
	exposed := map[string]json.RawMessage{"80/tcp": nil, "53/udp": nil, "443/tcp": nil, "65536/tcp": nil}
	published := []dockerPort{{"3010", "80", true}, {"3070", "8080", false}, {"3071", "8080", true}}
	got := traefikPorts(exposed, published)
	if !slices.Equal(got, []string{"80", "443", "8080"}) {
		t.Errorf("unexpected internal TCP ports: %q", got)
	}
}
