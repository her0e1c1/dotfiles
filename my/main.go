package main

import (
	"bufio"
	"errors"
	"fmt"
	"io"
	"log"
	"os"
	"os/exec"
	"strings"
	"syscall"
)

var errFailed = errors.New("diagnostic already printed")

func report(err error) int {
	switch e := err.(type) {
	case nil:
		return 0
	case *exec.ExitError:
		if status, ok := e.Sys().(syscall.WaitStatus); ok && status.Signaled() {
			return 128 + int(status.Signal())
		}
		return e.ExitCode()
	}
	if !errors.Is(err, errFailed) {
		log.New(os.Stderr, "", 0).Print(err)
	}
	return 1
}

func confirm(prompt string) (bool, error) {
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
			syscall.CloseOnExec(3)
			shell = os.NewFile(3, "my shell action")
			args = args[1:]
		case "--record":
			if len(args) != 2 {
				os.Exit(2)
			}
			os.Exit(report(recordVisit(args[1])))
		}
	}
	root := newCommand()
	root.SetArgs(args)
	cmd, err := root.ExecuteC()
	if err != nil && !cmd.SilenceErrors {
		os.Exit(2)
	}
	os.Exit(report(err))
}
