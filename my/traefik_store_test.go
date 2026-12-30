package main

import (
	"os"
	"os/exec"
	"path/filepath"
	"slices"
	"strings"
	"testing"
)

func TestTraefikRoutes(t *testing.T) {
	t.Setenv("HOME", t.TempDir())
	if err := os.MkdirAll(traefikDir(), 0o700); err != nil {
		t.Fatal(err)
	}
	web := traefikRoute{Host: "shop.localhost", Root: "/shop", Port: "5173"}
	api := traefikRoute{Host: "api.shop.localhost", Root: "/shop", Port: "3000"}
	var state traefikState
	for _, r := range []*traefikRoute{&web, &api, &web} {
		if err := state.add(t.Context(), r); err != nil {
			t.Fatal(err)
		}
	}
	conflict := web
	conflict.Port = "5174"
	if err := state.add(t.Context(), &conflict); err == nil {
		t.Error("accepted a different port for a registered hostname")
	}
	var loaded traefikState
	if err := loaded.load("unix:///docker.sock"); err != nil {
		t.Fatal(err)
	}
	if !slices.Equal(loaded.Routes, []traefikRoute{api, web}) {
		t.Errorf("registered routes: %+v", loaded.Routes)
	}
	config, err := os.ReadFile(filepath.Join(traefikDir(), "routes.toml"))
	if err != nil {
		t.Fatal(err)
	}
	want := "[http]\n[http.routers.route0]\nrule = \"Host(`api.shop.localhost`)\"\nservice = \"route0\"\n" +
		"[[http.services.route0.loadBalancer.servers]]\nurl = \"http://host.docker.internal:3000\"\n" +
		"[http.routers.route1]\nrule = \"Host(`shop.localhost`)\"\nservice = \"route1\"\n" +
		"[[http.services.route1.loadBalancer.servers]]\nurl = \"http://host.docker.internal:5173\"\n"
	if string(config) != want {
		t.Errorf("generated TOML:\n%s\nwant:\n%s", config, want)
	}
}

func TestTraefikReapsOnlyExitedOwners(t *testing.T) {
	t.Setenv("HOME", t.TempDir())
	if err := os.MkdirAll(traefikDir(), 0o700); err != nil {
		t.Fatal(err)
	}
	cmd := exec.CommandContext(t.Context(), "true")
	if err := cmd.Run(); err != nil {
		t.Fatal(err)
	}
	current := traefikRoute{Host: "current.localhost", Port: "3300", Owner: os.Getpid()}
	exited := traefikRoute{Host: "stale.localhost", Port: "3301", Owner: cmd.Process.Pid}
	manual := traefikRoute{Host: "manual.localhost", Port: "3302"}
	state := traefikState{Routes: []traefikRoute{current, exited, manual}}
	if err := state.save(); err != nil {
		t.Fatal(err)
	}
	var loaded traefikState
	if err := loaded.load("unix:///docker.sock"); err != nil {
		t.Fatal(err)
	}
	if !slices.Equal(loaded.Routes, []traefikRoute{current, manual}) {
		t.Fatalf("after reaping: %+v", loaded.Routes)
	}
	config, err := os.ReadFile(filepath.Join(traefikDir(), "routes.toml"))
	if err != nil || strings.Contains(string(config), exited.Host) {
		t.Fatalf("stale config: %s, %v", config, err)
	}
	old := current
	old.Owner = exited.Owner
	if err := loaded.remove(t.Context(), []traefikRoute{old}); err != nil || !slices.Contains(loaded.Routes, current) {
		t.Errorf("cleanup affected replacement: %v, %v", loaded.Routes, err)
	}
}
