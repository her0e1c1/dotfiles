package view

import (
	"context"
	"errors"
	"fmt"
	"net"
	"net/http"
	"net/url"
	"os"
	"strconv"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/shell"
)

func (o options) address(fallback uint16) string {
	if o.port == 0 {
		o.port = fallback
	}
	return net.JoinHostPort("127.0.0.1", strconv.Itoa(int(o.port)))
}

func open(ctx context.Context, address string) error {
	if _, err := fmt.Fprintln(os.Stderr, address); err != nil {
		return err
	}
	return shell.OpenURL(ctx, address)
}

func (o options) static(ctx context.Context, dir, file string) error {
	const port = 8121
	return serve(ctx, o.address(port), url.PathEscape(file), http.FileServerFS(os.DirFS(dir)))
}

func serve(ctx context.Context, addr, file string, handler http.Handler) error {
	var config net.ListenConfig
	listener, err := config.Listen(ctx, "tcp", addr)
	if err != nil {
		return err
	}
	const timeout = 10 * time.Second
	addr = listener.Addr().String()
	server := &http.Server{
		ReadHeaderTimeout: timeout,
		Handler: http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
			if r.Host != addr {
				http.Error(w, "Unexpected host", http.StatusForbidden)
				return
			}
			handler.ServeHTTP(w, r)
		}),
	}
	done := make(chan error, 1)
	go func() { done <- server.Serve(listener) }()
	if err := open(ctx, "http://"+addr+"/"+file); err != nil {
		return errors.Join(err, server.Close())
	}
	select {
	case err := <-done:
		return err
	case <-ctx.Done():
		return server.Close()
	}
}
