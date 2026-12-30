package cli_test

import (
	"os"
	"path/filepath"
	"slices"
	"testing"
)

func bashInitRun(t *testing.T, status int, code string, args ...string) string {
	t.Helper()
	flags := []string{"--noprofile", "--norc", "-ec", `eval "$(my init bash)"; ` + code, "bash"}
	return runCmd(t, status, "", "bash", slices.Concat(flags, args)...).out
}

func stub(t *testing.T, name, body string) {
	t.Helper()
	path := filepath.Join(os.Getenv("HOME"), "bin", name)
	writeFile(t, path, "#!/bin/bash\n"+body+"\n")
	if err := os.Chmod(path, 0o700); err != nil {
		t.Fatal(err)
	}
}

func stubPicker(t *testing.T) {
	t.Helper()
	stub(t, "fzf", `printf '%s\n' "$@" >"$HOME/args"
cat >"$HOME/candidates"
[[ -f "$HOME/selection" ]] || exit 130
cat "$HOME/selection"`)
}

func stubNavigation(t *testing.T) {
	t.Helper()
	stubPicker(t)
	stub(t, "pbcopy", `cat >"$HOME/clipboard"`)
}
