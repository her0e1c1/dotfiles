package traefik

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"os/signal"
	"strings"
	"syscall"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/lsof"
	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
	"golang.org/x/sys/unix"
)

func runApp(ctx context.Context, args []string, port tcp.Port, register func(tcp.Port) (func() error, error)) error {
	ctx, cancel := context.WithCancelCause(ctx)
	defer cancel(nil)
	defer process.CancelOnSignal(ctx, cancel)()

	app := process.Command(ctx, args[0], args[1:]...)
	app.Cancel = nil
	app.Stdin, app.Stdout = os.Stdin, os.Stdout
	group, err := unix.IoctlGetInt(0, unix.TIOCGPGRP)
	foreground := err == nil && group == unix.Getpgrp()
	app.SysProcAttr = &syscall.SysProcAttr{Setpgid: true, Foreground: foreground}
	if foreground {
		defer restoreTerminalGroup(group)
	}
	if err := app.Start(); err != nil {
		return err
	}
	return superviseApp(ctx, app, port, register)
}

func superviseApp(
	ctx context.Context, app *exec.Cmd, port tcp.Port, register func(tcp.Port) (func() error, error),
) error {
	pid := app.Process.Pid
	done := make(chan struct{})
	var result error
	timeout := errors.New("my traefik run: timed out waiting for the command to listen on a TCP port")
	startup, stop := context.WithTimeoutCause(ctx, time.Minute, timeout)
	defer stop()
	go func() {
		result = app.Wait()
		close(done)
		stop()
	}()
	detected, err := waitForPort(startup, pid, port)
	if errors.Is(err, context.Canceled) && ctx.Err() == nil {
		<-done
		return cmp.Or(result, errors.New("my traefik run: command exited before its TCP listener was detected"))
	}
	if err != nil {
		return stopApp(pid, done, err)
	}
	remove, err := register(detected)
	if err != nil {
		return stopApp(pid, done, err)
	}
	select {
	case <-done:
		err = result
	case <-ctx.Done():
		err = stopApp(pid, done, context.Cause(ctx))
	}
	cleanup := remove()
	if err != nil && cleanup != nil {
		process.Report(cleanup)
	}
	return cmp.Or(err, cleanup)
}

func restoreTerminalGroup(group int) {
	signal.Ignore(syscall.SIGTTOU)
	defer signal.Reset(syscall.SIGTTOU)
	if err := unix.IoctlSetPointerInt(0, unix.TIOCSPGRP, group); err != nil {
		process.Report(fmt.Errorf("my traefik run: restoring terminal: %w", err))
	}
}

func stopApp(pid int, done <-chan struct{}, cause error) error {
	select {
	case <-done:
		return cause
	default:
	}
	const (
		grace = 2 * time.Second
		poll  = 25 * time.Millisecond
	)
	sig := syscall.SIGTERM
	if s, ok := errors.AsType[process.SignalError](cause); ok {
		sig = syscall.Signal(s)
	}
	signalGroup := func(sig syscall.Signal) {
		if err := unix.Kill(-pid, sig); err != nil && !errors.Is(err, unix.ESRCH) {
			process.Report(fmt.Errorf("my traefik run: stopping command: %w", err))
		}
	}
	signalGroup(sig)
	deadline := time.Now().Add(grace)
	for unix.Kill(-pid, 0) == nil {
		if time.Now().After(deadline) {
			signalGroup(syscall.SIGKILL)
			break
		}
		time.Sleep(poll)
	}
	<-done
	return cause
}

func waitForPort(ctx context.Context, pid int, port tcp.Port) (tcp.Port, error) {
	const poll = 200 * time.Millisecond
	tick := time.NewTicker(poll)
	defer tick.Stop()
	for {
		fields, err := lsof.Group(ctx, pid)
		if ctx.Err() != nil {
			return 0, context.Cause(ctx)
		}
		if e, ok := errors.AsType[*exec.ExitError](err); err != nil && (!ok || e.ExitCode() != 1) {
			return 0, fmt.Errorf("my traefik run: finding TCP listeners: %w", err)
		}
		if selected, err := listener(fields, port); selected != 0 || err != nil {
			return selected, err
		}
		select {
		case <-ctx.Done():
			return 0, context.Cause(ctx)
		case <-tick.C:
		}
	}
}

func listener(fields string, port tcp.Port) (tcp.Port, error) {
	var selected tcp.Port
	for field := range strings.SplitSeq(fields, "\n") {
		if !strings.HasPrefix(field, "n") {
			continue
		}
		number, err := tcp.ParsePort(field[strings.LastIndexByte(field, ':')+1:])
		if err != nil || port != 0 && number != port {
			continue
		}
		if selected != 0 && number != selected {
			return 0, fmt.Errorf("my traefik run: multiple TCP ports (%s, %s). Choose one with --port", selected, number)
		}
		selected = number
	}
	if selected == 0 {
		return 0, nil
	}
	return selected, checkListener(fields, selected)
}

func checkListener(fields string, port tcp.Port) error {
	var loopback6 bool
	for field := range strings.SplitSeq(fields, "\n") {
		address, matched := strings.CutSuffix(field, ":"+port.String())
		if !matched {
			continue
		}
		switch address {
		case "n127.0.0.1", "n*", "n0.0.0.0", "n[::]":
			return nil
		case "n[::1]", "n::1":
			loopback6 = true
		}
	}
	if loopback6 {
		return fmt.Errorf("my traefik: port %s listens only on ::1. host.docker.internal may reach a different app. "+
			"Bind to IPv4, e.g. npm run dev -- --host 127.0.0.1", port)
	}
	return nil
}
