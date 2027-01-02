package traefik

import (
	"context"
	"errors"
	"io"
	"net"
	"strings"
	"syscall"
	"testing"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
)

func TestTraefikListener(t *testing.T) {
	const fields = "p123\nf8\nn[::1]:5173\nf9\nn*:5173\nf10\nn*:http\nn127.0.0.1:65536"
	const both = fields + "\np124\nf3\nn127.0.0.1:4000"
	for _, tc := range []struct {
		fields     string
		port, want tcp.Port
	}{
		{"", 0, 0},
		{fields, 0, 5173},
		{"n127.0.0.1:5173\nn[::1]:5173", 5173, 5173},
		{both, 4000, 4000},
		{both, 3000, 0},
	} {
		got, err := listener(tc.fields, tc.port)
		if got != tc.want || err != nil {
			t.Errorf("traefikListener(%q, %v) = %v, %v, want %v", tc.fields, tc.port, got, err, tc.want)
		}
	}
	if _, err := listener(both, 0); err == nil || !strings.Contains(err.Error(), "--port") {
		t.Errorf("multiple listeners returned %v, want --port hint", err)
	}
	const ipv6 = "n[::1]:5173\nn127.0.0.1:5174"
	if _, err := listener(ipv6, 5173); err == nil || !strings.Contains(err.Error(), "--host 127.0.0.1") {
		t.Errorf("IPv6 loopback returned %v, want IPv4 bind hint", err)
	}
}

func TestTraefikRunFollowsChildListenerAndCleansUp(t *testing.T) {
	const serve = `import socket
with socket.socket() as server:
    server.bind(("127.0.0.1", 0))
    server.listen()
    server.accept()[0].close()
`
	ctx, cancel := context.WithTimeout(t.Context(), 10*time.Second)
	defer cancel()
	args := []string{"sh", "-c", `"$@" & wait "$!" && exit 42`, "dev", "python3", "-c", serve}
	var removed bool
	err := runApp(ctx, args, 0, func(port tcp.Port) (func() error, error) {
		var dial net.Dialer
		conn, err := dial.DialContext(ctx, "tcp", "127.0.0.1:"+port.String())
		if err != nil {
			return nil, err
		}
		return func() error {
			removed = true
			return conn.Close()
		}, nil
	})
	if !removed || process.Report(err) != 42 {
		t.Errorf("removed = %t, command error = %v, want true and exit 42", removed, err)
	}
}

func TestTraefikRunStopsGroupOnCancellation(t *testing.T) {
	const serve = `import signal, socket
signal.signal(signal.SIGTERM, signal.SIG_IGN)
with socket.socket() as server:
    server.bind(("127.0.0.1", 0))
    server.listen()
    server.settimeout(10)
    with server.accept()[0] as conn:
        conn.settimeout(10)
        conn.recv(1)
`
	ctx, stop := context.WithTimeout(t.Context(), 10*time.Second)
	defer stop()
	ctx, cancel := context.WithCancelCause(ctx)
	defer cancel(nil)
	var removed bool
	args := []string{"sh", "-c", `"$@" & wait "$!"`, "dev", "python3", "-c", serve}
	want := process.SignalError(syscall.SIGTERM)
	err := runApp(ctx, args, 0, func(port tcp.Port) (func() error, error) {
		var dial net.Dialer
		conn, err := dial.DialContext(ctx, "tcp", "127.0.0.1:"+port.String())
		if err != nil {
			return nil, err
		}
		cancel(want)
		return func() error {
			removed = true
			if err := conn.SetReadDeadline(time.Now().Add(time.Second)); err != nil {
				t.Error(err)
			}
			if _, err := conn.Read(make([]byte, 1)); !errors.Is(err, io.EOF) {
				t.Errorf("server ignoring SIGTERM survived the wrapper: %v", err)
			}
			return conn.Close()
		}, nil
	})
	if !removed || !errors.Is(err, want) {
		t.Errorf("removed = %t, command error = %v, want true and %v", removed, err, want)
	}
}

func TestTraefikRunEarlyExit(t *testing.T) {
	err := runApp(t.Context(), []string{"sh", "-c", "exit 21"}, 0, func(tcp.Port) (func() error, error) {
		t.Error("registered a route for a command that did not listen")
		return nil, errors.New("unexpected registration")
	})
	if process.Report(err) != 21 {
		t.Errorf("got %v, want exit 21", err)
	}
}
