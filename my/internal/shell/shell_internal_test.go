package shell

import (
	"context"
	"errors"
	"io"
	"os/exec"
	"strings"
	"testing"
)

func TestAppendShellWords(t *testing.T) {
	for _, test := range []struct {
		prefix string
		words  []string
		quote  func(string) string
		want   string
	}{
		{"cp ./", []string{"my file", "next"}, EscapePath, "cp ./my\\ file next "},
		{"cat ", []string{"a'b", "one\ntwo"}, EscapePath, "cat a\\'b 'one\ntwo' "},
		{"開く ", []string{"日本語", "$(echo hi)"}, EscapePath, "開く 日本語 \\$\\(echo\\ hi\\) "},
		{"curl ", []string{"https://example.org/?a=1&b=2"}, Quote, "curl 'https://example.org/?a=1&b=2' "},
	} {
		if got := AppendWords(test.prefix, test.words, test.quote); got != test.want {
			t.Errorf("appendShellWords(%q, %q) = %q, want %q", test.prefix, test.words, got, test.want)
		}
	}
}

func TestReadlineRejectsNUL(t *testing.T) {
	sh := New(io.Discard)
	if err := sh.SetReadline("before", "after\x00"); err == nil || err.Error() != "Bash script contains a NUL byte" {
		t.Fatalf("SetReadline returned %v", err)
	}
}

func TestShellEdit(t *testing.T) {
	t.Setenv("EDITOR", "false")
	path, err := exec.LookPath("false")
	if err != nil {
		t.Fatal(err)
	}
	var script strings.Builder
	sh := New(&script)
	if err = sh.Edit(t.Context(), "", "", "a'b", "$(exit 1)"); err != nil {
		t.Fatal(err)
	}
	want := "command -- '" + path + "' '' 'a'\\''b' '$(exit 1)' \n"
	if got := script.String(); got != want {
		t.Fatalf("script = %q, want %q", got, want)
	}
	err = New(nil).Edit(t.Context(), "")
	if exit, ok := errors.AsType[*exec.ExitError](err); !ok || exit.ExitCode() != 1 {
		t.Fatalf("standalone false returned %v", err)
	}
}

func TestShellEditCanceled(t *testing.T) {
	t.Setenv("EDITOR", "false")
	ctx, cancel := context.WithCancel(t.Context())
	cancel()
	var script strings.Builder
	err := New(&script).Edit(ctx, "")
	if !errors.Is(err, context.Canceled) || script.Len() != 0 {
		t.Fatalf("canceled Edit returned %v and wrote %q", err, script.String())
	}
}
