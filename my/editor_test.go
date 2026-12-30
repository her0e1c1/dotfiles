package main

import (
	"bufio"
	"context"
	"os"
	"os/exec"
	"slices"
	"strings"
	"testing"
	"time"

	"github.com/creack/pty"
)

func TestEditorFileArgs(t *testing.T) {
	for _, test := range []struct {
		path, line string
		want       []string
	}{
		{"notes 1", "", []string{"notes 1"}},
		{"日本語", "12", []string{"日本語", "+12"}},
		{"-R", "3", []string{"./-R", "+3"}},
		{"+quit", "", []string{"./+quit"}},
		{"dir/+quit", "", []string{"dir/+quit"}},
	} {
		if got := editorFileArgs(test.path, test.line); !slices.Equal(got, test.want) {
			t.Errorf("editorFileArgs(%q, %q) = %q, want %q", test.path, test.line, got, test.want)
		}
	}
}

func TestOpenFile(t *testing.T) {
	home := setupCLI(t)
	stub(t, "record", `printf '%s\n' "$@" >opened`)
	t.Setenv("EDITOR", "record")
	writeFile(t, "my file", "")
	runCLI(t, 1, "", "open", "new file")
	for _, line := range []string{"0", "call quit()"} {
		runCLI(t, 1, "", "open", "my file", line)
	}
	checkAbsent(t, "new file", "opened", ".config/my/files")
	writeFile(t, "-my file", "")
	runCLI(t, 0, "", "open", "--", "-my file", "12")
	checkEqual(t, readFile(t, "opened"), "./-my file\n+12\n")
	checkEqual(t, readFile(t, ".config/my/files"), home+"/-my file\n")
}

func TestVimArguments(t *testing.T) {
	home := setupCLI(t)
	t.Setenv("EDITOR", "record")
	stub(t, "record", `printf '%s\n' "$@"`)
	mkdir(t, "work dir")
	info, err := os.Stat("work dir")
	if err != nil {
		t.Fatal(err)
	}
	for _, args := range [][]string{{"-R"}, {"+12"}, {"first file", "second"}, {"."}, {"work dir"}} {
		got := runCLI(t, 0, "", slices.Concat([]string{"vim", "--"}, args)...)
		checkEqual(t, got.out, strings.Join(args, "\n")+"\n")
	}
	if after, statErr := os.Stat("work dir"); statErr != nil || !after.ModTime().Equal(info.ModTime()) {
		t.Error("touched directory")
	}
	checkAbsent(t, "-R", "+12", "first file", "second", ".config/my/files")
	const name = "notes; touch ran"
	checkEqual(t, runCLI(t, 0, "", "vim", name).out, name+"\n")
	checkAbsent(t, "ran")
	checkEqual(t, readFile(t, name), "")
	checkEqual(t, readFile(t, ".config/my/files"), home+"/"+name+"\n")
	stub(t, "fzf", "cat")
	checkEqual(t, runCLI(t, 0, "", "vim").out, home+"/"+name+"\n")
}

func TestEditorJobControl(t *testing.T) {
	setupCLI(t)
	t.Setenv("TERM", "dumb")
	t.Setenv("PS1", "$ ")
	t.Setenv("EDITOR", "editor")
	stub(t, "editor", `echo EDITING; read -r line; echo "typed:$line"`)
	writeFile(t, "note", "")
	ctx, cancel := context.WithTimeout(t.Context(), 10*time.Second)
	defer cancel()
	cmd := exec.CommandContext(ctx, "bash", "--noprofile", "--norc", "-i")
	terminal, err := pty.Start(cmd)
	if err != nil {
		t.Fatal(err)
	}
	defer closeTestFile(t, terminal)
	scanner := bufio.NewScanner(terminal)
	for _, step := range []struct{ send, wait string }{
		{`eval "$(my init bash)"; my open note` + "\n", "EDITING"},
		{"\x1a", "Stopped"},
		{"echo back-at-$((1+1))\n", "back-at-2"},
		{"fg; exit\nhello\n", "typed:hello"},
	} {
		if _, writeErr := terminal.WriteString(step.send); writeErr != nil {
			t.Fatal(writeErr)
		}
		for {
			if !scanner.Scan() {
				t.Fatalf("waiting for %q: %v, %v", step.wait, scanner.Err(), ctx.Err())
			}
			if strings.Contains(scanner.Text(), step.wait) {
				break
			}
			t.Log(scanner.Text())
		}
	}
	finishTTY(t, terminal, cmd)
}
