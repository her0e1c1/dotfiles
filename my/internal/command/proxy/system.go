package proxy

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"net/url"
	"os"
	"path/filepath"
	"strings"

	"golang.org/x/sys/unix"
)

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
