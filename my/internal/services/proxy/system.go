package proxy

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"net/url"
	"os"
	"path/filepath"
	"regexp"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/her0e1c1/dotfiles/my/internal/tcp"
	"golang.org/x/sys/unix"
)

const (
	getSystemProxy  = "-getsocksfirewallproxy"
	systemProxyHost = "127.0.0.1"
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
	if _, ok := tcp.ParsePort(old.port); !ok || old.server == "" {
		return systemProxy{}, errors.New("cannot restore the SOCKS proxy address")
	}
	return old, nil
}

func (old systemProxy) usesTunnel(port string) bool {
	return old.enabled && old.port == port && (old.server == systemProxyHost || old.server == "localhost")
}

func (opts *options) systemTunnel(ctx context.Context, host string) error {
	home, err := os.UserHomeDir()
	if err != nil {
		return err
	}
	dir := filepath.Join(home, ".local", "state", "my")
	if mkdirErr := os.MkdirAll(dir, 0o700); mkdirErr != nil {
		return mkdirErr
	}
	name := "proxy-" + url.PathEscape(strings.ToLower(opts.service)) + ".lock"
	lock, err := unix.Open(filepath.Join(dir, name), unix.O_CREAT|unix.O_CLOEXEC|unix.O_NOFOLLOW|unix.O_RDWR, 0o600)
	if err != nil {
		return err
	}
	err = unix.Flock(lock, unix.LOCK_EX|unix.LOCK_NB)
	if errors.Is(err, unix.EWOULDBLOCK) {
		err = fmt.Errorf("my proxy: another system tunnel is already using %s", opts.service)
	}
	if err == nil {
		err = opts.tunnel(ctx, host, nil)
	}
	return cmp.Or(err, unix.Close(lock))
}

func enableSystemProxy(ctx context.Context, service, port string) (func() error, error) {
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
	set := tunnelCommand(ctx, "sudo", "networksetup", "-setsocksfirewallproxy", service, systemProxyHost, port)
	set.Stdin, set.Stdout = os.Stdin, os.Stdout
	err = set.Run()
	if err == nil {
		return restore, nil
	}
	return nil, cmp.Or(restore(), context.Cause(ctx), err)
}

func (old systemProxy) restore(ctx context.Context, service, port string) error {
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
	if old.port != "0" {
		failed = process.Run(ctx, "sudo", "networksetup", "-setsocksfirewallproxy", service, old.server, old.port)
	}
	if !old.enabled {
		if err := process.Run(ctx, "sudo", "networksetup", "-setsocksfirewallproxystate", service, "off"); err != nil {
			return err
		}
	}
	return failed
}
