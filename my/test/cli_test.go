package cli_test

import (
	"context"
	"errors"
	"io"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"syscall"
	"testing"
	"time"

	"github.com/creack/pty"
	"github.com/google/go-cmp/cmp"
	"github.com/her0e1c1/dotfiles/my/internal/app"
)

func TestMain(m *testing.M) {
	if filepath.Base(os.Args[0]) == "my" {
		os.Exit(app.Run(os.Args[1:]))
	}
	os.Exit(m.Run())
}

func setupCLI(t *testing.T) string {
	t.Helper()
	home, err := filepath.EvalSymlinks(t.TempDir())
	if err != nil {
		t.Fatal(err)
	}
	t.Chdir(home)
	bin := filepath.Join(home, "bin")
	mkdir(t, bin)
	exe, err := os.Executable()
	if err != nil {
		t.Fatal(err)
	}
	if err := os.Link(exe, filepath.Join(bin, "my")); err != nil {
		t.Fatal(err)
	}
	t.Setenv("HOME", home)
	t.Setenv("PATH", bin+":"+os.Getenv("PATH"))
	for _, key := range []string{
		"BASH_ENV", "GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE",
		"RIPGREP_CONFIG_PATH", "TMUX", "TMUX_PANE",
	} {
		t.Setenv(key, "")
		if err := os.Unsetenv(key); err != nil {
			t.Fatal(err)
		}
	}
	t.Setenv("GIT_CONFIG_NOSYSTEM", "1")
	t.Setenv("GIT_CONFIG_GLOBAL", os.DevNull)
	for _, role := range []string{"GIT_AUTHOR", "GIT_COMMITTER"} {
		t.Setenv(role+"_NAME", "test")
		t.Setenv(role+"_EMAIL", "test@example.org")
	}
	return home
}

type cliResult struct{ out, err string }

func myCommand(ctx context.Context, args ...string) *exec.Cmd {
	return exec.CommandContext(ctx, "my", args...)
}

func runCLI(t *testing.T, wantExit int, stdin string, args ...string) cliResult {
	t.Helper()
	return runCmd(t, wantExit, stdin, "my", args...)
}

func gitRun(t *testing.T, args ...string) string {
	t.Helper()
	return strings.TrimSpace(runCmd(t, 0, "", "git", args...).out)
}

func runCmd(t *testing.T, wantExit int, stdin, name string, args ...string) cliResult {
	t.Helper()
	cmd := exec.CommandContext(t.Context(), name, args...)
	var out, diagnostic strings.Builder
	cmd.Stdin, cmd.Stdout, cmd.Stderr = strings.NewReader(stdin), &out, &diagnostic
	err := cmd.Run()
	if cmd.ProcessState == nil || cmd.ProcessState.ExitCode() != wantExit {
		t.Fatalf("%q: %v (want exit %d)\nstdout: %s\nstderr: %s", cmd.Args, err, wantExit, out.String(), diagnostic.String())
	}
	return cliResult{out.String(), diagnostic.String()}
}

func checkWriteFailure(t *testing.T, stdin string, fd int, args ...string) {
	t.Helper()
	readOnly, err := os.Open(os.DevNull)
	if err != nil {
		t.Fatal(err)
	}
	defer closeTestFile(t, readOnly)
	cmd := myCommand(t.Context(), args...)
	cmd.Stdin = strings.NewReader(stdin)
	if fd == 1 {
		cmd.Stdout = readOnly
	} else {
		cmd.Stderr = readOnly
	}
	if err := cmd.Run(); cmd.ProcessState == nil || cmd.ProcessState.ExitCode() != 1 {
		t.Errorf("%q with unwritable fd %d: %v, want exit 1", cmd.Args, fd, err)
	}
}

func runTTY(t *testing.T, input string, args ...string) string {
	t.Helper()
	ctx, cancel := context.WithTimeout(t.Context(), 10*time.Second)
	defer cancel()
	cmd := myCommand(ctx, args...)
	terminal, err := pty.Start(cmd)
	if err != nil {
		t.Fatal(err)
	}
	defer closeTestFile(t, terminal)
	if _, writeErr := terminal.WriteString(input); writeErr != nil {
		t.Error(writeErr)
	}
	return finishTTY(t, terminal, cmd)
}

func finishTTY(t *testing.T, terminal *os.File, cmd *exec.Cmd) string {
	t.Helper()
	data, err := io.ReadAll(terminal)
	if err != nil && !errors.Is(err, syscall.EIO) {
		t.Error(err)
	}
	if waitErr := cmd.Wait(); waitErr != nil {
		t.Fatalf("%q: %v\n%s", cmd.Args, waitErr, data)
	}
	return strings.ReplaceAll(string(data), "\r\n", "\n")
}

func closeTestFile(t *testing.T, file *os.File) {
	t.Helper()
	if err := file.Close(); err != nil {
		t.Error(err)
	}
}

func mkdir(t *testing.T, path string) {
	t.Helper()
	if err := os.MkdirAll(path, 0o700); err != nil {
		t.Fatal(err)
	}
}

func writeFile(t *testing.T, path, data string) {
	t.Helper()
	mkdir(t, filepath.Dir(path))
	if err := os.WriteFile(path, []byte(data), 0o600); err != nil {
		t.Fatal(err)
	}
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

func readFile(t *testing.T, path string) string {
	t.Helper()
	data, err := os.ReadFile(path)
	if err != nil {
		t.Fatal(err)
	}
	return string(data)
}

func exists(t *testing.T, path string) bool {
	t.Helper()
	_, err := os.Lstat(path)
	if err != nil && !errors.Is(err, os.ErrNotExist) {
		t.Fatal(err)
	}
	return err == nil
}

func checkAbsent(t *testing.T, paths ...string) {
	t.Helper()
	for _, path := range paths {
		if exists(t, path) {
			t.Errorf("unexpected file %q", path)
		}
	}
}

func checkEqual(t *testing.T, got, want string) {
	t.Helper()
	if diff := cmp.Diff(want, got); diff != "" {
		t.Errorf("(-want +got):\n%s", diff)
	}
}

func checkContains(t *testing.T, got string, parts ...string) {
	t.Helper()
	for _, part := range parts {
		if !strings.Contains(got, part) {
			t.Errorf("%q does not contain %q", got, part)
		}
	}
}

func denyAccess(t *testing.T, paths ...string) {
	t.Helper()
	for _, path := range paths {
		if err := os.Chmod(path, 0); err != nil {
			t.Fatal(err)
		}
		t.Cleanup(func() {
			if err := os.Chmod(path, 0o700); err != nil {
				t.Error(err)
			}
		})
	}
}
