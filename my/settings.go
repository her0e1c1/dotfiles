package main

import (
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"regexp"
	"slices"
	"strings"

	"github.com/BurntSushi/toml"
	"golang.org/x/sys/unix"
)

// home/.config/my/my.toml describes each setting and shows its default.
type settings struct {
	DirectoryHistory string   `toml:"directory_history"`
	FileHistory      string   `toml:"file_history"`
	GoKinds          []string `toml:"go_kinds"`
	HighlightColor   string   `toml:"highlight_color"`
	IPURL            string   `toml:"ip_url"`
	IPTimeout        int      `toml:"ip_timeout"`
	PortKillSignal   string   `toml:"port_kill_signal"`
}

func defaultSettings() settings {
	return settings{
		DirectoryHistory: inHome("~/.mydirs"),
		FileHistory:      inHome("~/.recent_files"),
		GoKinds:          []string{"repo", "dir", "file", "branch"},
		HighlightColor:   "1;33",
		IPURL:            "https://api.ipify.org",
		IPTimeout:        5,
		PortKillSignal:   "KILL",
	}
}

func inHome(path string) string {
	if rest, ok := strings.CutPrefix(path, "~/"); ok {
		return filepath.Join(os.Getenv("HOME"), rest)
	}
	return path
}

// Only the commands that use a setting call this, so a mistake in the file leaves the others alone.
func loadSettings() (settings, error) {
	path := inHome("~/.config/my/my.toml")
	s := defaultSettings()
	meta, err := toml.DecodeFile(path, &s)
	if errors.Is(err, os.ErrNotExist) {
		return s, nil
	}
	if unknown := meta.Undecoded(); err == nil && len(unknown) > 0 {
		err = fmt.Errorf("unknown setting %s", unknown[0])
	}
	if err == nil {
		s.DirectoryHistory = inHome(s.DirectoryHistory)
		s.FileHistory = inHome(s.FileHistory)
		err = s.validate()
	}
	if err != nil {
		return settings{}, fmt.Errorf("%s: %w", path, err)
	}
	return s, nil
}

var ansiColor = regexp.MustCompile(`^[0-9;]*$`)

func (s settings) validate() error {
	// A relative path would name another file in each directory.
	if !filepath.IsAbs(s.DirectoryHistory) {
		return fmt.Errorf("directory_history: %q must start with / or ~/", s.DirectoryHistory)
	}
	if !filepath.IsAbs(s.FileHistory) {
		return fmt.Errorf("file_history: %q must start with / or ~/", s.FileHistory)
	}
	for _, kind := range s.GoKinds {
		if !slices.Contains(defaultSettings().GoKinds, kind) {
			return fmt.Errorf("go_kinds: unknown kind %q", kind)
		}
	}
	if !ansiColor.MatchString(s.HighlightColor) {
		return fmt.Errorf("highlight_color: %q is not a list of numbers such as 1;33", s.HighlightColor)
	}
	// curl waits forever with 0.
	if s.IPTimeout < 1 {
		return errors.New("ip_timeout: must be at least 1 second")
	}
	if unix.SignalNum("SIG"+s.PortKillSignal) == 0 {
		return fmt.Errorf("port_kill_signal: unknown signal %q, use a name such as TERM", s.PortKillSignal)
	}
	return nil
}
