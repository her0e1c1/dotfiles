package main

import (
	"bufio"
	"cmp"
	"context"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"os/signal"
	"syscall"
	"time"
)

var errProxyClosed = errors.New("my proxy: SSH disconnected")

func (opts *proxyOptions) tunnel(ctx context.Context, host string, child []string) error {
	ctx, cancel := context.WithCancelCause(ctx)
	defer cancel(nil)
	stop := cancelOnSignal(ctx, cancel)
	defer stop()

	address := "127.0.0.1:" + opts.port
	ssh, err := startProxy(ctx, host, address)
	if err != nil {
		return cmp.Or(context.Cause(ctx), err)
	}
	closed := make(chan struct{})
	go func() {
		defer close(closed)
		cancel(cmp.Or(ssh.Wait(), errProxyClosed))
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

func (opts *proxyOptions) serve(ctx context.Context, host, url string) error {
	var restore func() error
	if opts.system {
		var err error
		restore, err = enableSystemProxy(ctx, opts.service, opts.port)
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
	if errors.Is(err, errProxyClosed) {
		return nil
	}
	return err
}

func proxyProcess(ctx context.Context, name string, args ...string) *exec.Cmd {
	const grace = 2 * time.Second
	cmd := subprocess(ctx, name, args...)
	cmd.Cancel = func() error {
		if sig, ok := errors.AsType[signalError](context.Cause(ctx)); ok {
			return cmd.Process.Signal(syscall.Signal(sig))
		}
		return cmd.Process.Signal(syscall.SIGTERM)
	}
	cmd.WaitDelay = grace
	return cmd
}

func startProxy(ctx context.Context, host, address string) (*exec.Cmd, error) {
	ssh := proxyProcess(ctx, "ssh", "-nNT", "-S", "none",
		"-o", "ForkAfterAuthentication=no", "-o", "ClearAllForwardings=no",
		"-o", "ExitOnForwardFailure=yes", "-o", "PermitLocalCommand=yes",
		"-o", "LocalCommand=echo ready", "-D", address, "--", host)
	stdout, err := ssh.StdoutPipe()
	if err != nil {
		return nil, err
	}
	if err := ssh.Start(); err != nil {
		return nil, err
	}
	lines := bufio.NewScanner(stdout)
	for lines.Scan() {
		if lines.Text() == "ready" {
			return ssh, nil
		}
	}
	if err := ssh.Wait(); err != nil {
		return nil, err
	}
	return nil, errors.New("my proxy: SSH exited before the tunnel was ready")
}

func runProxied(ctx context.Context, url string, args []string) error {
	child := proxyProcess(ctx, args[0], args[1:]...)
	child.Stdin, child.Stdout = os.Stdin, os.Stdout
	child.Env = append(child.Environ(),
		"ALL_PROXY="+url, "all_proxy="+url,
		"HTTP_PROXY="+url, "http_proxy="+url,
		"HTTPS_PROXY="+url, "https_proxy="+url,
		"NO_PROXY=", "no_proxy=")
	return child.Run()
}

func cancelOnSignal(ctx context.Context, cancel context.CancelCauseFunc) func() {
	signals := make(chan os.Signal, 1)
	signal.Notify(signals, os.Interrupt, syscall.SIGHUP, syscall.SIGTERM)
	go func() {
		select {
		case s := <-signals:
			if sig, ok := s.(syscall.Signal); ok {
				cancel(signalError(sig))
			}
		case <-ctx.Done():
		}
	}()
	return func() { signal.Stop(signals) }
}
