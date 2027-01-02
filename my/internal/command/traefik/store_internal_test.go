package traefik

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
	if err := os.MkdirAll(configDir(), 0o700); err != nil {
		t.Fatal(err)
	}
	web := route{Host: "shop.localhost", Root: "/shop", Port: 5173}
	api := route{Host: "api.shop.localhost", Root: "/shop", Port: 3000}
	var state registry
	for _, r := range []*route{&web, &api, &web} {
		if err := state.add(t.Context(), r); err != nil {
			t.Fatal(err)
		}
	}
	conflict := web
	conflict.Port = 5174
	if err := state.add(t.Context(), &conflict); err == nil {
		t.Error("accepted a different port for a registered hostname")
	}
	var loaded registry
	if err := loaded.load("unix:///docker.sock"); err != nil {
		t.Fatal(err)
	}
	if !slices.Equal(loaded.Routes, []route{api, web}) {
		t.Errorf("registered routes: %+v", loaded.Routes)
	}
	config, err := os.ReadFile(filepath.Join(configDir(), "routes.toml"))
	if err != nil {
		t.Fatal(err)
	}
	want := "[http]\n[http.routers.route0]\nrule = \"Host(`api.shop.localhost`)\"\nservice = \"route0\"\n" +
		"[[http.services.route0.loadBalancer.servers]]\nurl = \"http://host.docker.internal:3000\"\n" +
		"[http.routers.route1]\nrule = \"Host(`shop.localhost`)\"\nservice = \"route1\"\n" +
		"[[http.services.route1.loadBalancer.servers]]\nurl = \"http://host.docker.internal:5173\"\n"
	if string(config) != want {
		t.Errorf("config = %q, want %q", config, want)
	}
}

func TestTraefikSavesPortsAsStrings(t *testing.T) {
	t.Setenv("HOME", t.TempDir())
	if err := os.MkdirAll(configDir(), 0o700); err != nil {
		t.Fatal(err)
	}
	state := registry{Routes: []route{{Host: "shop.localhost", Port: 3000}}}
	if err := state.save(); err != nil {
		t.Fatal(err)
	}
	saved, err := os.ReadFile(statePath())
	if err != nil || !strings.Contains(string(saved), `"port": "3000"`) {
		t.Errorf("saved routes = %s, %v, want ports as JSON strings", saved, err)
	}
}

func TestTraefikReapsOnlyExitedOwners(t *testing.T) {
	t.Setenv("HOME", t.TempDir())
	if err := os.MkdirAll(configDir(), 0o700); err != nil {
		t.Fatal(err)
	}
	cmd := exec.CommandContext(t.Context(), "true")
	if err := cmd.Run(); err != nil {
		t.Fatal(err)
	}
	current := route{Host: "current.localhost", Port: 3300, Owner: os.Getpid()}
	exited := route{Host: "stale.localhost", Port: 3301, Owner: cmd.Process.Pid}
	manual := route{Host: "manual.localhost", Port: 3302}
	state := registry{Routes: []route{current, exited, manual}}
	if err := state.save(); err != nil {
		t.Fatal(err)
	}
	var loaded registry
	if err := loaded.load("unix:///docker.sock"); err != nil {
		t.Fatal(err)
	}
	if !slices.Equal(loaded.Routes, []route{current, manual}) {
		t.Fatalf("after reaping: %+v", loaded.Routes)
	}
	config, err := os.ReadFile(filepath.Join(configDir(), "routes.toml"))
	if err != nil {
		t.Fatal(err)
	}
	if strings.Contains(string(config), exited.Host) {
		t.Fatalf("stale config: %s", config)
	}
	old := current
	old.Owner = exited.Owner
	if err := loaded.remove(t.Context(), []route{old}); err != nil || !slices.Contains(loaded.Routes, current) {
		t.Errorf("cleanup affected replacement: %v, %v", loaded.Routes, err)
	}
}
