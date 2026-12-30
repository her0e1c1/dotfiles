package view

import (
	"context"
	"errors"
	"log"
	"net"
	"net/http"
	"net/url"
	"path/filepath"
	"strings"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/tcp"
)

func (o options) spec(ctx context.Context, path string) error {
	root, err := filepath.Abs(filepath.Dir(path))
	if err != nil {
		return err
	}
	image, variable, port := "swaggerapi/swagger-ui", "URL", "8080"
	if o.format == redoc {
		image, variable, port = "redocly/redoc", "SPEC_URL", "80"
	}
	return o.docker(ctx, port, "-v", root+":/usr/share/nginx/html/spec:ro", "-e",
		variable+"=/spec/"+url.PathEscape(filepath.Base(path)), image)
}

func mysqlAddress(target string) (string, string, error) {
	target = strings.TrimPrefix(target, "mysql://")
	if target == "" {
		return "127.0.0.1", "3306", nil
	}
	if strings.ContainsAny(target, "/@?# \t\n") {
		return "", "", errors.New("my view: expected MySQL host[:port] without credentials")
	}
	if !strings.Contains(target, ":") {
		return target, "3306", nil
	}
	host, port, err := net.SplitHostPort(target)
	if _, ok := tcp.ParsePort(port); err != nil || !ok || host == "" {
		return "", "", errors.New("my view: invalid MySQL host or port")
	}
	return host, port, nil
}

func (o options) database(ctx context.Context, target string) error {
	host, port, err := mysqlAddress(target)
	if err != nil {
		return err
	}
	if o.tui {
		return process.Run(ctx, "mycli", "--host", host, "--port", port)
	}
	if host == "localhost" || net.ParseIP(host).IsLoopback() {
		host = "host.docker.internal"
	}
	return o.docker(ctx, "8080", "--add-host", "host.docker.internal:host-gateway",
		"-e", "ADMINER_DEFAULT_SERVER="+net.JoinHostPort(host, port), "adminer:6.3.2")
}

func (o options) docker(ctx context.Context, port string, args ...string) error {
	const defaultPort = 8080
	addr := o.address(defaultPort)
	args = append([]string{"run", "--rm", "-p", addr + ":" + port}, args...)
	child, cancel := context.WithCancel(ctx)
	defer cancel()
	go openWhenReady(child, "http://"+addr+"/")
	return process.Run(ctx, "docker", args...)
}

func openWhenReady(ctx context.Context, address string) {
	const interval = 200 * time.Millisecond
	ticker := time.NewTicker(interval)
	defer ticker.Stop()
	client := http.Client{
		Timeout:       time.Second,
		CheckRedirect: func(*http.Request, []*http.Request) error { return http.ErrUseLastResponse },
	}
	for {
		select {
		case <-ctx.Done():
			return
		case <-ticker.C:
			req, err := http.NewRequestWithContext(ctx, http.MethodGet, address, http.NoBody)
			if err != nil {
				return
			}
			response, err := client.Do(req)
			if err != nil {
				continue
			}
			if err := response.Body.Close(); err != nil {
				continue
			}
			if err := open(ctx, address); err != nil {
				log.Print(err)
			}
			return
		}
	}
}
