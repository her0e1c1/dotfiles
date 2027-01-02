package proxy

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"os"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/networksetup"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/ssh"
	"github.com/her0e1c1/dotfiles/my/internal/util/process"
)

var errDisconnected = errors.New("my proxy: SSH disconnected")

func (opts *options) tunnel(ctx context.Context, host string, child []string) error {
	ctx, cancel := context.WithCancelCause(ctx)
	defer cancel(nil)
	stop := process.CancelOnSignal(ctx, cancel)
	defer stop()

	address := "127.0.0.1:" + opts.port.String()
	tunnel, err := ssh.StartTunnel(ctx, host, address)
	if err != nil {
		return cmp.Or(context.Cause(ctx), err)
	}
	closed := make(chan struct{})
	go func() {
		defer close(closed)
		cancel(cmp.Or(tunnel.Wait(), errDisconnected))
	}()
	defer func() {
		cancel(nil)
		<-closed
	}()

	url := "socks5h://" + address
	if len(child) != 0 {
		err := runProxied(ctx, url, child)
		return cmp.Or(context.Cause(ctx), err)
	}
	return opts.serve(ctx, host, url)
}

func (opts *options) serve(ctx context.Context, host, url string) error {
	var restore func() error
	if opts.system {
		var err error
		restore, err = networksetup.EnableSOCKS(ctx, opts.service, opts.port)
		if err != nil {
			return err
		}
	}
	_, err := fmt.Fprintf(os.Stderr, "%s via %s (Ctrl-C to stop)\n", url, host)
	if err == nil {
		<-ctx.Done()
		err = context.Cause(ctx)
	}
	if restore != nil {
		if restoreErr := restore(); restoreErr != nil {
			return restoreErr
		}
	}
	if errors.Is(err, errDisconnected) {
		return nil
	}
	return err
}

func runProxied(ctx context.Context, url string, args []string) error {
	child := process.SignalCommand(ctx, args[0], args[1:]...)
	child.Stdin, child.Stdout = os.Stdin, os.Stdout
	child.Env = append(child.Environ(),
		"ALL_PROXY="+url, "all_proxy="+url,
		"HTTP_PROXY="+url, "http_proxy="+url,
		"HTTPS_PROXY="+url, "https_proxy="+url,
		"NO_PROXY=", "no_proxy=")
	return child.Run()
}
