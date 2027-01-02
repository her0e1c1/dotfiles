package open

import (
	"bufio"
	"context"
	"errors"
	"fmt"
	"io"
	"os"
	"os/exec"
	"path/filepath"
	"syscall"

	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
)

func pickPaths(ctx context.Context, pick picker.Picker, menu *picker.Menu) (string, error) {
	rows, stop, err := streamCandidates(ctx)
	if err != nil {
		return "", err
	}
	selected, err := pick.Stream(ctx, rows, menu)
	return selected, errors.Join(err, stop())
}

func streamCandidates(ctx context.Context) (*os.File, func() error, error) {
	recent, err := history.Files()
	if err != nil {
		return nil, nil, err
	}
	current, err := os.Getwd()
	if err != nil {
		return nil, nil, err
	}
	searchCtx, cancel := context.WithCancel(ctx)
	search := exec.CommandContext(searchCtx, "rg", "--files", "--sort", "path", "--no-messages")
	search.Stderr = os.Stderr
	found, err := search.StdoutPipe()
	if err != nil {
		cancel()
		return nil, nil, err
	}
	rows, input, err := os.Pipe()
	if err != nil {
		cancel()
		return nil, nil, err
	}
	if startErr := search.Start(); startErr != nil {
		cancel()
		return nil, nil, startErr
	}
	written := make(chan error, 1)
	go func() { written <- writeCandidates(input, recent, current, found) }()
	return rows, func() error {
		cancel()
		closeErr := rows.Close()
		writeErr := <-written
		if errors.Is(writeErr, syscall.EPIPE) {
			writeErr = nil
		}
		waitErr := search.Wait()
		if _, exited := errors.AsType[*exec.ExitError](waitErr); exited || errors.Is(waitErr, context.Canceled) {
			waitErr = nil
		}
		return errors.Join(closeErr, writeErr, waitErr)
	}, nil
}

func writeCandidates(input io.WriteCloser, recent []string, current string, found io.Reader) (err error) {
	defer func() {
		if closeErr := input.Close(); err == nil {
			err = closeErr
		}
	}()
	listed := make(map[string]bool, len(recent))
	for _, path := range recent {
		listed[path] = true
		if _, err := fmt.Fprintln(input, path); err != nil {
			return err
		}
	}
	files := bufio.NewScanner(found)
	for files.Scan() {
		if err := writeDirectories(input, listed, files.Text()); err != nil {
			return err
		}
		if listed[filepath.Join(current, files.Text())] {
			continue
		}
		if _, err := fmt.Fprintln(input, files.Text()); err != nil {
			return err
		}
	}
	return files.Err()
}

func writeDirectories(input io.Writer, listed map[string]bool, path string) error {
	for i, char := range path {
		if char != '/' {
			continue
		}
		dir := path[:i+1]
		if listed[dir] {
			continue
		}
		listed[dir] = true
		if _, err := fmt.Fprintln(input, dir); err != nil {
			return err
		}
	}
	return nil
}
