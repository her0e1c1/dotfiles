package main

import (
	"os"
	"path/filepath"
	"reflect"
	"regexp"
	"strings"
	"testing"

	"github.com/google/go-cmp/cmp"
)

const settingsFile = "../home/.config/my/my.toml"

func writeSettings(t *testing.T, data string) {
	t.Helper()
	home := t.TempDir()
	t.Setenv("HOME", home)
	path := filepath.Join(home, ".config", "my", "my.toml")
	if err := os.MkdirAll(filepath.Dir(path), 0o700); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(path, []byte(data), 0o600); err != nil {
		t.Fatal(err)
	}
}

func checkSettings(t *testing.T, input string, change func(*settings)) {
	t.Helper()
	want := defaultSettings()
	if change != nil {
		change(&want)
	}
	got, err := loadSettings()
	if err != nil {
		t.Errorf("loadSettings(%q): %v", input, err)
		return
	}
	if diff := cmp.Diff(want, got); diff != "" {
		t.Errorf("loadSettings(%q) (-want +got):\n%s", input, diff)
	}
}

func TestLoadSettings(t *testing.T) {
	t.Setenv("HOME", t.TempDir())
	checkSettings(t, "without a file", nil)

	for data, change := range map[string]func(*settings){
		"":                   nil,
		"# ip_timeout = 2\n": nil,
		"ip_timeout = 2\ngo_kinds = [\"file\"]\n": func(s *settings) {
			s.IPTimeout, s.GoKinds = 2, []string{"file"}
		},
		"directory_history = \"/data/visits\"\nfile_history = \"~/data/files\"\n": func(s *settings) {
			s.DirectoryHistory = "/data/visits"
			s.FileHistory = filepath.Join(os.Getenv("HOME"), "data", "files")
		},
	} {
		writeSettings(t, data)
		checkSettings(t, data, change)
	}
}

func TestLoadSettingsNamesTheMistake(t *testing.T) {
	for data, want := range map[string]string{
		"\nip_timeout =":                 "line 2",
		"ip_timeout = \"5\"":             "ip_timeout",
		"ip_timeot = 5":                  "ip_timeot",
		"ip_timeout = 0":                 "ip_timeout",
		"directory_history = \"visits\"": "directory_history",
		"file_history = \"\"":            "file_history",
		"go_kinds = [\"repos\"]":         "repos",
		"highlight_color = \"yellow\"":   "yellow",
		"port_kill_signal = \"9\"":       `"9"`,
		"port_kill_signal = \"SIGHUP\"":  "SIGHUP",
	} {
		writeSettings(t, data)
		_, err := loadSettings()
		if err == nil || !strings.Contains(err.Error(), ".config/my/my.toml: ") || !strings.Contains(err.Error(), want) {
			t.Errorf("loadSettings(%q) = %v, want the path and %s", data, err, want)
		}
	}
}

func TestSettingsFileShowsTheDefaults(t *testing.T) {
	data, err := os.ReadFile(settingsFile)
	if err != nil {
		t.Fatal(err)
	}
	writeSettings(t, string(data))
	if _, err := loadSettings(); err != nil {
		t.Error(err)
	}
	for _, line := range regexp.MustCompile(`(?m)^# (\w+ = .*)$`).FindAllStringSubmatch(string(data), -1) {
		writeSettings(t, line[1])
		checkSettings(t, line[1], nil)
	}
	for _, field := range reflect.VisibleFields(reflect.TypeFor[settings]()) {
		key := field.Tag.Get("toml")
		if !regexp.MustCompile(`(?m)^(# )?` + key + ` = `).Match(data) {
			t.Errorf("%s does not list %s", settingsFile, key)
		}
	}
}
