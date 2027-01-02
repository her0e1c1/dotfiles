package traefik

import (
	"encoding/json"
	"slices"
	"strings"
	"testing"
)

func TestTraefikRunArgs(t *testing.T) {
	for system, gateway := range map[string]bool{"Docker Desktop": false, "Debian GNU/Linux": true} {
		args := runArgs("/config directory", "9876", system)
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
	published := []string{"80", "8080", "8080"}
	got := targetPorts(exposed, published)
	if !slices.Equal(got, []string{"80", "443", "8080"}) {
		t.Errorf("unexpected internal TCP ports: %q", got)
	}
}
