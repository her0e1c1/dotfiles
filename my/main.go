package main

import (
	"bufio"
	"context"
	"errors"
	"fmt"
	"io"
	"log"
	"os"
	"os/exec"
	"strings"
	"syscall"
	"time"
)

const (
	signalExitBase = 128
	interruptExit  = signalExitBase + int(syscall.SIGINT)
)

var errFailed = errors.New("diagnostic already printed")

type signalError syscall.Signal

func (s signalError) Error() string {
	return syscall.Signal(s).String()
}

func report(err error) int {
	switch e := err.(type) {
	case nil:
		return 0
	case signalError:
		return signalExitBase + int(e)
	case *exec.ExitError:
		if status, ok := e.Sys().(syscall.WaitStatus); ok && status.Signaled() {
			return signalExitBase + int(status.Signal())
		}
		return e.ExitCode()
	}
	if !errors.Is(err, errFailed) {
		log.New(os.Stderr, "", 0).Print(err)
	}
	return 1
}

func confirm(prompt string) (bool, error) {
	return confirmFrom(bufio.NewReader(os.Stdin), prompt)
}

func confirmFrom(input *bufio.Reader, prompt string) (bool, error) {
	if _, err := fmt.Fprint(os.Stderr, prompt); err != nil {
		return false, err
	}
	answer, err := input.ReadString('\n')
	if errors.Is(err, io.EOF) {
		return false, nil
	}
	if err != nil {
		return false, err
	}
	return strings.EqualFold(strings.TrimSpace(answer), "y"), nil
}

func run(ctx context.Context, name string, args ...string) error {
	return runWithInput(ctx, os.Stdin, name, args...)
}

func subprocess(ctx context.Context, name string, args ...string) *exec.Cmd {
	cmd := exec.CommandContext(ctx, name, args...)
	cmd.Stderr = os.Stderr
	return cmd
}

func runWithInput(ctx context.Context, input io.Reader, name string, args ...string) error {
	cmd := subprocess(ctx, name, args...)
	cmd.Stdin, cmd.Stdout = input, os.Stdout
	return cmd.Run()
}

func output(ctx context.Context, name string, args ...string) (string, error) {
	out, err := subprocess(ctx, name, args...).Output()
	return strings.TrimRight(string(out), "\n"), err
}

func quietOutput(ctx context.Context, name string, args ...string) (string, error) {
	cmd := exec.CommandContext(ctx, name, args...)
	if _, bounded := ctx.Deadline(); bounded {
		const pipeGrace = 100 * time.Millisecond
		cmd.WaitDelay = pipeGrace
	}
	out, err := cmd.Output()
	return strings.TrimRight(string(out), "\n"), err
}

var shell *os.File

func changeDirectory(path string, list bool) error {
	if shell == nil {
		_, err := fmt.Println(path)
		return err
	}
	if list {
		return runInShell("__my_cd", path)
	}
	return runInShell("builtin cd --", path)
}

func runInShell(command string, args ...string) error {
	words := append(make([]string, 0, 1+len(args)), command)
	for _, arg := range args {
		words = append(words, shellQuote(arg))
	}
	_, err := fmt.Fprint(shell, strings.Join(words, " "))
	return err
}

func shellQuote(word string) string {
	return "'" + strings.ReplaceAll(word, "'", `'\''`) + "'"
}

func main() {
	const usageErrorExit = 2
	args := os.Args[1:]
	if len(args) > 0 {
		switch args[0] {
		case "--shell":
			const shellFD = 3
			syscall.CloseOnExec(shellFD)
			shell = os.NewFile(shellFD, "my shell command")
			args = args[1:]
		case "--record":
			const recordArgCount = 2
			if len(args) != recordArgCount {
				os.Exit(usageErrorExit)
			}
			os.Exit(report(recordVisit(args[1])))
		}
	}
	root := newCommand()
	root.SetArgs(args)
	cmd, err := root.ExecuteC()
	if err != nil && !cmd.SilenceErrors {
		os.Exit(usageErrorExit)
	}
	os.Exit(report(err))
}
