package networksetup

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"os"
	"regexp"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
)

const (
	getSystemProxy  = "-getsocksfirewallproxy"
	systemProxyHost = "127.0.0.1"
)

type systemProxy struct {
	enabled bool
	server  string
	port    tcp.Port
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
	old := systemProxy{enabled: fields[1] == "Yes", server: fields[2], port: 0}
	if !old.enabled && old.server == "" && fields[3] == "0" {
		return old, nil
	}
	port, err := tcp.ParsePort(fields[3])
	if err != nil || old.server == "" {
		return systemProxy{}, errors.New("cannot restore the SOCKS proxy address")
	}
	old.port = port
	return old, nil
}

func (old systemProxy) usesTunnel(port tcp.Port) bool {
	return old.enabled && old.port == port && (old.server == systemProxyHost || old.server == "localhost")
}

func EnableSOCKS(ctx context.Context, service string, port tcp.Port) (func() error, error) {
	saved, err := process.Output(ctx, "networksetup", getSystemProxy, service)
	if err != nil {
		return nil, fmt.Errorf("my proxy: cannot read the SOCKS proxy of %s: %w", service, err)
	}
	old, err := parseSystemProxy(saved)
	if err != nil {
		return nil, fmt.Errorf("my proxy: %s is unchanged: %w", service, err)
	}
	if old.usesTunnel(port) {
		return nil, fmt.Errorf("my proxy: %s already uses %s:%s. If no tunnel is running, turn it off:\n"+
			"  sudo networksetup -setsocksfirewallproxystate %s off", service, old.server, port, shell.Quote(service))
	}
	cleanup := context.WithoutCancel(ctx)
	restore := func() error {
		restoreErr := old.restore(cleanup, service, port)
		if restoreErr != nil {
			process.Report(fmt.Errorf("my proxy: cannot restore the SOCKS proxy of %s. Set it back by hand to:\n%s",
				service, saved))
		}
		return restoreErr
	}
	set := process.SignalCommand(ctx, "sudo", "networksetup", "-setsocksfirewallproxy", service, systemProxyHost,
		port.String())
	set.Stdin, set.Stdout = os.Stdin, os.Stdout
	err = set.Run()
	if err == nil {
		return restore, nil
	}
	return nil, cmp.Or(restore(), context.Cause(ctx), err)
}

func (old systemProxy) restore(ctx context.Context, service string, port tcp.Port) error {
	current, err := process.Output(ctx, "networksetup", getSystemProxy, service)
	if err != nil {
		return err
	}
	proxy, err := parseSystemProxy(current)
	if err != nil || proxy == old {
		return err
	}
	if proxy != (systemProxy{enabled: true, server: systemProxyHost, port: port}) {
		_, err := fmt.Fprintf(os.Stderr, "my proxy: the SOCKS proxy of %s changed. Keeping the new settings.\n", service)
		return err
	}
	var failed error
	if old.port != 0 {
		failed = process.Run(ctx, "sudo", "networksetup", "-setsocksfirewallproxy", service, old.server, old.port.String())
	}
	if !old.enabled {
		if err := process.Run(ctx, "sudo", "networksetup", "-setsocksfirewallproxystate", service, "off"); err != nil {
			return err
		}
	}
	return failed
}
