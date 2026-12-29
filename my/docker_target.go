package main

import (
	"context"
	"errors"
	"fmt"
	"net/url"
	"strings"
)

type dockerTarget struct {
	name, endpoint string
}

func inspectDockerTarget(ctx context.Context) (dockerTarget, error) {
	const format = `{{.Name}} {{ (index .Endpoints "docker").Host }}`
	raw, err := quietOutput(ctx, "docker", "context", "inspect", dockerFormat, format)
	if err != nil {
		return dockerTarget{}, fmt.Errorf("my docker: cannot determine the Docker context and endpoint: %w", err)
	}
	name, endpoint, _ := strings.Cut(raw, " ")
	if name == "" || !strings.Contains(endpoint, "://") || strings.ContainsAny(raw, "\r\n\t") {
		return dockerTarget{}, errors.New("my docker: invalid Docker context or endpoint")
	}
	return dockerTarget{name: name, endpoint: endpoint}, nil
}

func (t dockerTarget) String() string {
	return t.name + " " + t.endpoint
}

func (t dockerTarget) local() bool {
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

func (t dockerTarget) check(ctx context.Context) error {
	current, err := inspectDockerTarget(ctx)
	if err != nil {
		return err
	}
	if current != t {
		return fmt.Errorf("my docker: Docker target changed from %q to %q", t, current)
	}
	return nil
}
