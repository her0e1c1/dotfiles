package main

import (
	"os"
	"path/filepath"
	"reflect"
	"regexp"
	"strings"
	"testing"
)

const settingsFile = "../home/.config/my/my.toml"

func writeSettings(t *testing.T, data string) {
	t.Helper()
	t.Setenv("HOME", t.TempDir())
	path := filepath.Join(os.Getenv("HOME"), ".config/my/my.toml")
	if err := os.MkdirAll(filepath.Dir(path), 0700); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(path, []byte(data), 0600); err != nil {
		t.Fatal(err)
	}
}

func TestLoadSettings(t *testing.T) {
	t.Setenv("HOME", t.TempDir())
	if got, err := loadSettings(); err != nil || !reflect.DeepEqual(got, defaultSettings()) {
		t.Errorf("without a file: %+v, %v", got, err)
	}

	for data, change := range map[string]func(*settings){
		"":                   func(*settings) {},
		"# ip_timeout = 2\n": func(*settings) {},
		"ip_timeout = 2\ngo_kinds = [\"file\"]\n": func(s *settings) {
			s.IPTimeout, s.GoKinds = 2, []string{"file"}
		},
		"directory_history = \"/data/visits\"\nfile_history = \"~/data/files\"\n": func(s *settings) {
			s.DirectoryHistory = "/data/visits"
			s.FileHistory = filepath.Join(os.Getenv("HOME"), "data/files")
		},
	} {
		writeSettings(t, data)
		want := defaultSettings()
		change(&want)
		if got, err := loadSettings(); err != nil || !reflect.DeepEqual(got, want) {
			t.Errorf("loadSettings(%q) = %+v, %v, want %+v", data, got, err, want)
		}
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

// The file may change a setting, so compare only the defaults that it still shows as comments.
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
		if got, err := loadSettings(); err != nil || !reflect.DeepEqual(got, defaultSettings()) {
			t.Errorf("%s is not the default: %+v, %v", line[1], got, err)
		}
	}
	for _, field := range reflect.VisibleFields(reflect.TypeFor[settings]()) {
		key := field.Tag.Get("toml")
		if !regexp.MustCompile(`(?m)^(# )?` + key + ` = `).Match(data) {
			t.Errorf("%s does not list %s", settingsFile, key)
		}
	}
}
