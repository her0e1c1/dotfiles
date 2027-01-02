package traefik

import (
	"encoding/json"
	"slices"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
)

func TestTraefikPorts(t *testing.T) {
	exposed := map[string]json.RawMessage{"80/tcp": nil, "53/udp": nil, "443/tcp": nil, "65536/tcp": nil}
	published := []tcp.Port{80, 8080, 8080}
	got := targetPorts(exposed, published)
	if !slices.Equal(got, []tcp.Port{80, 443, 8080}) {
		t.Errorf("unexpected internal TCP ports: %v", got)
	}
}
