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

	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/history"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/rg"
)

func pickFile(ctx context.Context, pick fzf.Picker) (string, error) {
	rows, stop, err := streamCandidates(ctx)
	if err != nil {
		return "", err
	}
	selected, err := pick.Stream(ctx, rows, fzf.Paths("File", "open", nil))
	stopErr := stop()
	if err != nil {
		return "", err
	}
	return history.EditorPath(selected), stopErr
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
	search := rg.SortedFiles(searchCtx)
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
		if listed[filepath.Join(current, files.Text())] {
			continue
		}
		if _, err := fmt.Fprintln(input, files.Text()); err != nil {
			return err
		}
	}
	return files.Err()
}
