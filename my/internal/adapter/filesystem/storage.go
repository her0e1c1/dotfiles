package filesystem

import (
	"bytes"
	"errors"
	"fmt"
	"os"
	"path/filepath"

	"golang.org/x/sys/unix"
)

func RegularFile(path string) bool {
	info, err := os.Stat(path)
	return err == nil && info.Mode().IsRegular()
}

func Directory(path string) bool {
	info, err := os.Stat(path)
	return err == nil && info.IsDir()
}

func WithoutCurrent(directories []string) []string {
	current, err := os.Stat(".")
	if err != nil {
		return directories
	}
	var others []string
	for _, path := range directories {
		if info, err := os.Stat(path); err != nil || !os.SameFile(info, current) {
			others = append(others, path)
		}
	}
	return others
}

func WithLock(path string, edit func() error) error {
	lock, err := os.OpenFile(path+".lock", os.O_CREATE|os.O_WRONLY, 0o600)
	if err != nil {
		return err
	}
	for {
		err = unix.Flock(int(lock.Fd()), unix.LOCK_EX)
		if !errors.Is(err, unix.EINTR) {
			break
		}
	}
	if err == nil {
		err = edit()
	}
	return errors.Join(err, lock.Close())
}

func InHome(path string) string {
	return filepath.Join(os.Getenv("HOME"), path)
}

func ReplaceFile(path, updated string, expected []byte, mode os.FileMode) error {
	tmp, err := os.CreateTemp(filepath.Dir(path), ".my-*")
	if err != nil {
		return err
	}
	_, err = tmp.WriteString(updated)
	if err == nil && mode != 0o600 {
		err = tmp.Chmod(mode)
	}
	err = errors.Join(err, tmp.Close())
	if err == nil && expected != nil {
		err = CheckContents(path, expected)
	}
	if err == nil {
		err = os.Rename(tmp.Name(), path)
	}
	if err != nil {
		return errors.Join(err, os.Remove(tmp.Name()))
	}
	return nil
}

func CheckContents(path string, expected []byte) error {
	current, err := os.ReadFile(path)
	if err != nil {
		return err
	}
	if !bytes.Equal(current, expected) {
		return fmt.Errorf("%s changed since it was read", path)
	}
	return nil
}

func SameDirectory(a, b string) bool {
	left, err := os.Stat(a)
	if err != nil {
		return false
	}
	right, err := os.Stat(b)
	return err == nil && os.SameFile(left, right)
}
