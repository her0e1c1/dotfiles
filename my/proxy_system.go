package main

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"os"
	"regexp"
)

type systemProxy struct {
	enabled bool
	server  string
	port    string
}

var systemProxyFormat = regexp.MustCompile(`^Enabled: (Yes|No)
Server: ([^\n]*)
Port: ([0-9]+)
Authenticated Proxy Enabled: ([0-9]+)$`)

func parseSystemProxy(saved string) (systemProxy, error) {
	fields := systemProxyFormat.FindStringSubmatch(saved)
	if fields == nil {
		return systemProxy{}, errors.New("cannot read the SOCKS proxy settings")
	}
	if fields[4] != "0" {
		return systemProxy{}, errors.New("cannot restore a SOCKS proxy with a login")
	}
	old := systemProxy{enabled: fields[1] == "Yes", server: fields[2], port: fields[3]}
	if !old.enabled && old.server == "" && old.port == "0" {
		return old, nil
	}
	if _, ok := parsePort(old.port); !ok || old.server == "" {
		return systemProxy{}, errors.New("cannot restore the SOCKS proxy address")
	}
	return old, nil
}

func (old systemProxy) usesTunnel(port string) bool {
	return old.enabled && old.port == port && (old.server == "127.0.0.1" || old.server == "localhost")
}

func enableSystemProxy(ctx context.Context, service, port string) (func() error, error) {
	const get = "-getsocksfirewallproxy"
	saved, err := output(ctx, "networksetup", get, service)
	if err != nil {
		return nil, fmt.Errorf("my proxy: cannot read the SOCKS proxy of %s: %w", service, err)
	}
	old, err := parseSystemProxy(saved)
	if err != nil {
		return nil, fmt.Errorf("my proxy: %s is unchanged: %w", service, err)
	}
	if old.usesTunnel(port) {
		return nil, fmt.Errorf("my proxy: %s already uses %s:%s. If no tunnel is running, turn it off:\n"+
			"  sudo networksetup -setsocksfirewallproxystate %s off", service, old.server, port, shellQuote(service))
	}
	cleanup := context.WithoutCancel(ctx)
	restore := func() error {
		restoreErr := old.restore(cleanup, service)
		if restoreErr != nil {
			report(fmt.Errorf("my proxy: cannot restore the SOCKS proxy of %s. Set it back by hand to:\n%s", service, saved))
		}
		return restoreErr
	}
	set := proxyProcess(ctx, "sudo", "networksetup", "-setsocksfirewallproxy", service, "127.0.0.1", port)
	set.Stdin, set.Stdout = os.Stdin, os.Stdout
	err = set.Run()
	if err == nil {
		return restore, nil
	}
	if current, readErr := output(cleanup, "networksetup", get, service); readErr != nil || current != saved {
		if restoreErr := restore(); restoreErr != nil {
			return nil, restoreErr
		}
	}
	return nil, cmp.Or(context.Cause(ctx), err)
}

func (old systemProxy) restore(ctx context.Context, service string) error {
	var failed error
	if old.port != "0" {
		failed = run(ctx, "sudo", "networksetup", "-setsocksfirewallproxy", service, old.server, old.port)
	}
	if !old.enabled {
		if err := run(ctx, "sudo", "networksetup", "-setsocksfirewallproxystate", service, "off"); err != nil {
			return err
		}
	}
	return failed
}
