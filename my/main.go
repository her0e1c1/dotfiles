package main

import (
	"errors"
	"fmt"
	"os"
	"os/exec"
	"strings"
	"syscall"
)

const help = `Usage: my {command_history|ch|directory_history|dh|file_history|fh} {edit | list [term ... [--delete]] | copy [query] | delete [query] | clean}
       my {file_history|fh} open [query]
       my {repository_history|rh} [list [term ...] | cd [query] | copy [query]]
       my {branch_history|bh} [list [--all] [term ...] | copy [--all] [query] | switch [query]]
       my {port|pt} [list [PORT] | {find|open|info|cd|kill} PORT | pick [info|open|cd]]
       my ip [local|global]
       my go [query]
       my env
       my doctor`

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

func dispatch(args []string) error {
	if len(args) == 0 {
		return usage(help)
	}
	name, rest := args[0], args[1:]
	switch name {
	case "port", "pt":
		return port(rest)
	case "ip":
		return ip(rest)
	case "env":
		return env(rest)
	case "doctor":
		return doctor(rest)
	case "go":
		return navigate(rest)
	default:
		return history(name, rest)
	}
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
