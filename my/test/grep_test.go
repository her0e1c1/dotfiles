package cli_test

import (
	"testing"
)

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
