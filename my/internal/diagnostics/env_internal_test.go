package diagnostics

import (
	"os"
	"path/filepath"
	"testing"
)

func TestTargetProject(t *testing.T) {
	for data, want := range map[string]string{
		"":                           "",
		"GOOGLE_CLOUD_PROJECT=app\n": "app",
		"  export GOOGLE_CLOUD_PROJECT = 'my-app' # x":           "my-app",
		"GOOGLE_CLOUD_PROJECT=old\nGOOGLE_CLOUD_PROJECT=\"new\"": "new",
		"GOOGLE_CLOUD_PROJECT=old\nGOOGLE_CLOUD_PROJECT=":        "",
		"MY_GOOGLE_CLOUD_PROJECT=dev\n#GOOGLE_CLOUD_PROJECT=app": "",
	} {
		path := filepath.Join(t.TempDir(), "target.env")
		if err := os.WriteFile(path, []byte(data), 0o600); err != nil {
			t.Fatal(err)
		}
		if got := targetProject(path); got != want {
			t.Errorf("targetProject(%q) = %q, want %q", data, got, want)
		}
	}
}
