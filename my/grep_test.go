package main

import (
	"errors"
	"strconv"
	"strings"
	"testing"
)

func TestGrepLocation(t *testing.T) {
	path, line, err := grepLocation("./a:b c\x00123:match:with:colons\n")
	if err != nil || path != "./a:b c" || line != "123" {
		t.Fatalf("got %q, %q, %v", path, line, err)
	}
	for _, row := range []string{"", "file:12:match", "\x001:match", "file\x001", "file\x000:", "file\x00quit:"} {
		if _, _, err := grepLocation(row); !errors.Is(err, errSelection) {
			t.Errorf("grepLocation(%q) returned %v", row, err)
		}
	}
}

func FuzzGrepLocation(f *testing.F) {
	f.Add("./a:b c", 123, "match:with:colons\n")
	f.Add("日本語", 1, "\x00:")
	f.Add("", 1, "match")
	f.Add("file", 0, "")
	f.Fuzz(func(t *testing.T, path string, number int, match string) {
		if strings.Contains(path, "\x00") {
			t.Skip()
		}
		line := strconv.Itoa(number)
		row := path + "\x00" + line + ":" + match
		gotPath, gotLine, err := grepLocation(row)
		if path == "" || number < 1 {
			if !errors.Is(err, errSelection) {
				t.Fatalf("grepLocation(%q) returned %v, want a selection error", row, err)
			}
			return
		}
		if err != nil || gotPath != path || gotLine != line {
			t.Fatalf("grepLocation(%q) = %q, %q, %v, want %q, %q, nil", row, gotPath, gotLine, err, path, line)
		}
	})
}

func TestGrep(t *testing.T) {
	home := setupCLI(t)
	t.Setenv("EDITOR", "echo")
	writeFile(t, "work/.git/ignored", "-needle\n")
	writeFile(t, "work/.a:b c", "first\n-needle:match\n")
	stub(t, "fzf", `printf '%s\n' "$@" >"$HOME/args"
cat >"$HOME/candidates"
[[ -s "$HOME/candidates" ]] || exit 1
head -n 1 "$HOME/candidates"`)
	t.Chdir("work")
	checkWriteFailure(t, "needle\n", 2, "grep")
	checkAbsent(t, home+"/candidates")
	checkEqual(t, runCLI(t, 0, "", "grep", "--", "-needle", "extra").out, "./.a:b c +2\n")
	checkEqual(t, readFile(t, home+"/candidates"), "./.a:b c\x002:-needle:match\n")
	checkContains(t, readFile(t, home+"/args"), "Grep > ")
	checkEqual(t, readFile(t, home+"/.config/my/files"), home+"/work/.a:b c\n")
	checkEqual(t, runCLI(t, 0, " \tneedle\t \n", "grep").out, "./.a:b c +2\n")
	runCLI(t, 1, "", "grep", " needle ")
	runCLI(t, 1, "", "grep", "missing")
	runCLI(t, 2, "", "grep", "[")
	mkdir(t, "locked")
	denyAccess(t, "locked")
	checkContains(t, runCLI(t, 1, "", "grep", "missing").err, "locked")
	runCLI(t, 2, "", "grep", "[")
}

func TestGrepCancel(t *testing.T) {
	home := setupCLI(t)
	stubPicker(t)
	writeFile(t, "work/data", "needle")
	t.Chdir("work")
	checkEqual(t, runCLI(t, 1, "needle\n", "grep").err, "Enter search word: ")
	checkContains(t, readFile(t, home+"/candidates"), "needle")
	checkAbsent(t, home+"/.config/my/files")
}
