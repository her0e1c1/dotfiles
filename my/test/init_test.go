package cli_test

import (
	"os"
	"testing"
)

func TestInitBash(t *testing.T) {
	setupCLI(t)
	for _, args := range [][]string{{"init"}, {"init", "zsh"}, {"init", "bash", "extra"}} {
		runCLI(t, 2, "", args...)
	}
	initCode := runCLI(t, 0, "", "init", "bash")
	checkEqual(t, initCode.err, "")
	runCmd(t, 0, initCode.out, "bash", "-n")
	const checkout = "a'b $(touch ran)"
	mkdir(t, checkout)
	if err := os.Link("bin/my", checkout+"/my"); err != nil {
		t.Fatal(err)
	}
	got := runCmd(t, 0, "", "bash", "--noprofile", "--norc", "-ec",
		`PATH=/bin:/usr/bin
eval "$("$1/my" init bash)"
cd /
my --help`, "bash", checkout)
	checkContains(t, got.out, "Usage:")
	checkAbsent(t, "ran")
}

func TestInitPrompt(t *testing.T) {
	home := setupCLI(t)
	t.Setenv("HISTFILE", home+"/history")
	const history = "echo one\necho one\n"
	writeFile(t, "history", history)
	const initShell = `PROMPT_COMMAND=previous
eval "$(my init bash)"
eval "$(my init bash)"
printf '%s' "$PROMPT_COMMAND"`
	checkEqual(t, runCmd(t, 0, "", "bash", "--noprofile", "--norc", "-ec", initShell).out, "previous")
	const settings = `settings() { alias; bind -X; bind -s; }
before=$(settings)
` + initShell + `
[[ $(settings) == "$before" && -z $(declare -F copy) ]]`
	checkEqual(t, runCmd(t, 0, "", "bash", "--noprofile", "--norc", "-eic", settings).out, "__my_hook;previous")
	checkEqual(t, readFile(t, "history"), history)
}

func TestShellScript(t *testing.T) {
	home := setupCLI(t)
	path := home + "/it's $(touch ran)"
	mkdir(t, path)
	writeFile(t, ".config/my/dirs", path+"\n")
	stub(t, "fzf", `if { echo 'touch ran' >&3; } 2>/dev/null; then exit 1; fi
cat`)
	checkEqual(t, runCLI(t, 0, "", "hd", "cd").out, path+"\n")
	checkEqual(t, bashInitRun(t, 0, `__my_cd() { return 42; }; my hd cd; pwd`), path+"\n")
	stub(t, "editor", `printf '<%s>\n' "$@"
exit 23`)
	checkEqual(t, bashInitRun(t, 23, `editor() { return 1; }
EDITOR=editor my vim -- '' $'line\nbreak' '$(touch ran)'`), "<>\n<line\nbreak>\n<$(touch ran)>\n")
	stub(t, "reply", `echo 'touch ran'
echo 'echo applied' >&3
exit "$2"`)
	checkEqual(t, bashInitRun(t, 0, `__my_bin=reply my 0`), "touch ran\napplied\n")
	checkEqual(t, bashInitRun(t, 42, `__my_bin=reply my 42`), "touch ran\n")
	checkAbsent(t, "ran")
}
