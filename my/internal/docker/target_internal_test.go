package docker

import "testing"

func TestDockerLocalEndpoints(t *testing.T) {
	for _, endpoint := range []string{"tcp://localhost:2375", "tcp://127.0.0.1:2375", "tcp://[::1]:2375"} {
		if !(Target{endpoint: endpoint}).Local() {
			t.Errorf("local endpoint %q rejected", endpoint)
		}
	}
}
