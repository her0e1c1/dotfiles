package docker

import (
	"context"
	"errors"
	"fmt"
	"net/url"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

type Target struct {
	name, endpoint string
}

func InspectTarget(ctx context.Context) (Target, error) {
	const format = `{{.Name}} {{ (index .Endpoints "docker").Host }}`
	raw, err := process.QuietOutput(ctx, "docker", "context", "inspect", formatFlag, format)
	if err != nil {
		return Target{}, fmt.Errorf("my docker: cannot determine the Docker context and endpoint: %w", err)
	}
	name, endpoint, _ := strings.Cut(raw, " ")
	if name == "" || !strings.Contains(endpoint, "://") || strings.ContainsAny(raw, "\r\n\t") {
		return Target{}, errors.New("my docker: invalid Docker context or endpoint")
	}
	return Target{name: name, endpoint: endpoint}, nil
}

func (t Target) String() string {
	return t.name + " " + t.endpoint
}

func (t Target) Endpoint() string {
	return t.endpoint
}

func (t Target) Local() bool {
	endpoint, err := url.Parse(t.endpoint)
	if err != nil {
		return false
	}
	if endpoint.Scheme == "unix" {
		return true
	}
	switch endpoint.Hostname() {
	case "localhost", "127.0.0.1", "::1":
		return endpoint.Scheme == "tcp"
	}
	return false
}

func (t Target) Check(ctx context.Context) error {
	current, err := InspectTarget(ctx)
	if err != nil {
		return err
	}
	if current != t {
		return fmt.Errorf("my docker: Docker target changed from %q to %q", t, current)
	}
	return nil
}

func ContextName(ctx context.Context) (string, error) {
	return process.QuietOutput(ctx, "docker", "context", "show")
}
