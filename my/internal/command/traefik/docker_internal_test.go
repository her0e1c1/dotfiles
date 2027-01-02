package traefik

import (
	"encoding/json"
	"slices"
	"testing"
)

func TestTraefikPorts(t *testing.T) {
	exposed := map[string]json.RawMessage{"80/tcp": nil, "53/udp": nil, "443/tcp": nil, "65536/tcp": nil}
	published := []string{"80", "8080", "8080"}
	got := targetPorts(exposed, published)
	if !slices.Equal(got, []string{"80", "443", "8080"}) {
		t.Errorf("unexpected internal TCP ports: %q", got)
	}
}
