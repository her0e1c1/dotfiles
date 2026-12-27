package main

import (
	"os"
	"path/filepath"
	"testing"
)

func TestTargetProject(t *testing.T) {
	path := filepath.Join(t.TempDir(), "target.toml")
	for _, test := range []struct {
		data  string
		want  string
		valid bool
	}{
		{"project = 'demo-project'\n[other]\nproject = 123", "demo-project", true},
		{"[other]\nproject = 'other-project'", "", true},
		{"project = 123", "", false},
		{"project = '$(touch unexpected)'", "", false},
		{"project = 'demo-project'\nunfinished = ", "", false},
	} {
		if err := os.WriteFile(path, []byte(test.data), 0o600); err != nil {
			t.Fatal(err)
		}
		got, valid := targetProject(path)
		if got != test.want || valid != test.valid {
			t.Errorf("targetProject(%q) = (%q, %t), want (%q, %t)", test.data, got, valid, test.want, test.valid)
		}
	}
}
