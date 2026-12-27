package main

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
)

func TestLoadTarget(t *testing.T) {
	path := filepath.Join(t.TempDir(), "target.toml")
	for _, data := range []string{
		`project = "demo-project"`, `project = 'demo-project' # shared`,
		"project = 'demo-project'\n[cb.API]\ntrigger = 'deploy'\nsubstitutions = { _ENV = 'dev' }",
		"project = 'demo-project'\n[sql]\npassword = 'a=b # $secret'",
	} {
		if err := os.WriteFile(path, []byte(data), 0o600); err != nil {
			t.Fatal(err)
		}
		got, err := loadTarget(path)
		if err != nil || got.Project != "demo-project" {
			t.Fatalf("loadTarget returned %v, %v", got, err)
		}
	}
}

func TestInvalidTarget(t *testing.T) {
	path := filepath.Join(t.TempDir(), "target.toml")
	for _, data := range []string{
		`project = "$(touch unexpected)"`, `sql.password = "secret`, `location = 2`,
		"project = 'demo-project'\nPROJECT = 'other-project'",
		"delete_enabled = false\nDELETE_ENABLED = true",
		"[cb.api]\ntrigger = 'one'\nTRIGGER = 'two'",
		`delete_enabled = "true"`, `sql.passwrod = "secret"`,
		`cb."a b".trigger = "deploy"`, "project = 'first-project'\nproject = 'second-project'",
	} {
		if err := os.WriteFile(path, []byte(data), 0o600); err != nil {
			t.Fatal(err)
		}
		if _, err := loadTarget(path); err == nil || strings.Contains(err.Error(), "secret") {
			t.Errorf("expected a safe diagnostic for %q, got %v", data, err)
		}
	}
}
