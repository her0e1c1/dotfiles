package main

import (
	"errors"
	"fmt"
	"os"
	"os/exec"
	"strings"
	"syscall"
)

type usage string

func (u usage) Error() string { return string(u) }

var errFailed = errors.New("diagnostic already printed")

func report(err error) int {
	switch e := err.(type) {
	case nil:
		return 0
	case usage:
		fmt.Fprintln(os.Stderr, e)
		return 2
	case *exec.ExitError:
		if status := e.Sys().(syscall.WaitStatus); status.Signaled() {
			return 128 + int(status.Signal())
		}
		return e.ExitCode()
	}
	if err != errFailed {
		fmt.Fprintln(os.Stderr, err)
	}
	return 1
}

func run(name string, args ...string) error {
	cmd := exec.Command(name, args...)
	cmd.Stdin, cmd.Stdout, cmd.Stderr = os.Stdin, os.Stdout, os.Stderr
	return cmd.Run()
}

func output(name string, args ...string) (string, error) {
	cmd := exec.Command(name, args...)
	cmd.Stderr = os.Stderr
	out, err := cmd.Output()
	return strings.TrimRight(string(out), "\n"), err
}

func quietOutput(name string, args ...string) (string, error) {
	out, err := exec.Command(name, args...).Output()
	return strings.TrimRight(string(out), "\n"), err
}

// The Bash function captures only this descriptor. Stdout remains a terminal
// or a pipe. Put the action last so Bash preserves trailing newlines in value.
var shell *os.File

func shellAction(action, value string) error {
	if shell == nil {
		return errors.New("Use the my function from the Bash profile for this action.")
	}
	_, err := fmt.Fprint(shell, value, "\n", action)
	return err
}

func main() {
	args := os.Args[1:]
	if len(args) > 0 {
		switch args[0] {
		case "--shell":
			// External tools must never write to the shell's action channel.
			syscall.CloseOnExec(3)
			shell = os.NewFile(3, "my shell action")
			args = args[1:]
		case "--complete":
			complete(args[1:])
			return
		case "--record":
			if len(args) != 3 {
				os.Exit(2)
			}
			os.Exit(report(recordPath(args[1], args[2])))
		}
	}
	os.Exit(report(dispatch(args)))
}
