package main

import (
	"os"
	"path/filepath"
	"testing"
)

func TestTargetSettings(t *testing.T) {
	for data, want := range map[string][2]string{
		"": {"", ""},
		"ENVIRONMENT=prod\nGOOGLE_CLOUD_PROJECT=app\n":           {"prod", "app"},
		"  export GOOGLE_CLOUD_PROJECT = 'my-app' # x":           {"", "my-app"},
		"GOOGLE_CLOUD_PROJECT=old\nGOOGLE_CLOUD_PROJECT=\"new\"": {"", "new"},
		"ENVIRONMENT=secret":                                     {"unknown", ""},
		"MY_ENVIRONMENT=dev\n#GOOGLE_CLOUD_PROJECT=app":          {"", ""},
	} {
		path := filepath.Join(t.TempDir(), "target.env")
		if err := os.WriteFile(path, []byte(data), 0600); err != nil {
			t.Fatal(err)
		}
		if environment, project := targetSettings(path); environment != want[0] || project != want[1] {
			t.Errorf("targetSettings(%q) = %q, %q, want %q", data, environment, project, want)
		}
	}
}
