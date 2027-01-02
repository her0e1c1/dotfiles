package process

import (
	"bufio"
	"context"
	"errors"
	"fmt"
	"io"
	"log"
	"os"
	"os/exec"
	"os/signal"
	"strings"
	"syscall"
	"time"
)

func HasCommand(name string) bool {
	_, err := exec.LookPath(name)
	return err == nil
}

const (
	signalExitBase = 128
	InterruptExit  = signalExitBase + int(syscall.SIGINT)
)

var ErrFailed = errors.New("diagnostic already printed")

type SignalError syscall.Signal

func (s SignalError) Error() string {
	return syscall.Signal(s).String()
}

type CanceledError int

func (c CanceledError) Error() string {
	return "selection canceled"
}

func Report(err error) int {
	switch e := err.(type) {
	case nil:
		return 0
	case SignalError:
		return signalExitBase + int(e)
	case CanceledError:
		return int(e)
	case *exec.ExitError:
		if status, ok := e.Sys().(syscall.WaitStatus); ok && status.Signaled() {
			return signalExitBase + int(status.Signal())
		}
		return e.ExitCode()
	}
	if !errors.Is(err, ErrFailed) {
		log.New(os.Stderr, "", 0).Print(err)
	}
	return 1
}

func Each[T any](ctx context.Context, items []T, do func(T) error) error {
	var failed error
	for _, item := range items {
		if err := ctx.Err(); err != nil {
			return err
		}
		if err := do(item); err != nil {
			Report(err)
			failed = ErrFailed
		}
	}
	return failed
}

func Confirm(prompt string) (bool, error) {
	if _, err := fmt.Fprint(os.Stderr, prompt); err != nil {
		return false, err
	}
	answer, err := bufio.NewReader(os.Stdin).ReadString('\n')
	if errors.Is(err, io.EOF) {
		return false, nil
	}
	if err != nil {
		return false, err
	}
	return strings.EqualFold(strings.TrimSpace(answer), "y"), nil
}

func Run(ctx context.Context, name string, args ...string) error {
	return RunWithInput(ctx, os.Stdin, name, args...)
}

func Command(ctx context.Context, name string, args ...string) *exec.Cmd {
	cmd := exec.CommandContext(ctx, name, args...)
	cmd.Stderr = os.Stderr
	return cmd
}

func RunWithInput(ctx context.Context, input io.Reader, name string, args ...string) error {
	cmd := Command(ctx, name, args...)
	cmd.Stdin, cmd.Stdout = input, os.Stdout
	return cmd.Run()
}

func Output(ctx context.Context, name string, args ...string) (string, error) {
	out, err := Command(ctx, name, args...).Output()
	return strings.TrimRight(string(out), "\n"), err
}

func QuietCommand(ctx context.Context, name string, args ...string) *exec.Cmd {
	cmd := exec.CommandContext(ctx, name, args...)
	if _, bounded := ctx.Deadline(); bounded {
		const pipeGrace = time.Second
		cmd.WaitDelay = pipeGrace
	}
	return cmd
}

func QuietOutput(ctx context.Context, name string, args ...string) (string, error) {
	out, err := QuietCommand(ctx, name, args...).Output()
	return strings.TrimRight(string(out), "\n"), err
}

func CancelOnSignal(ctx context.Context, cancel context.CancelCauseFunc) func() {
	signals := make(chan os.Signal, 1)
	signal.Notify(signals, os.Interrupt, syscall.SIGHUP, syscall.SIGTERM)
	go func() {
		select {
		case s := <-signals:
			if sig, ok := s.(syscall.Signal); ok {
				cancel(SignalError(sig))
			}
		case <-ctx.Done():
		}
	}()
	return func() { signal.Stop(signals) }
}

func SignalCommand(ctx context.Context, name string, args ...string) *exec.Cmd {
	const grace = 2 * time.Second
	cmd := Command(ctx, name, args...)
	cmd.Cancel = func() error {
		if sig, ok := errors.AsType[SignalError](context.Cause(ctx)); ok {
			return cmd.Process.Signal(syscall.Signal(sig))
		}
		return cmd.Process.Signal(syscall.SIGTERM)
	}
	cmd.WaitDelay = grace
	return cmd
}
