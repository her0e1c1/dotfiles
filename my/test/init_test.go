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

func TestInitLeavesCdToProfile(t *testing.T) {
	setupCLI(t)
	stub(t, "reply", `printf '%s\0/\0' "$2" >&3`)
	got := bashInitRun(t, 0, `declare -F __my_cd && exit 1
__my_cd() { echo "custom $1"; }
eval "$(my init bash)"
__my_bin=reply
my cd
my cd-quiet
pwd`)
	checkEqual(t, got, "custom /\n/\n")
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

func TestShellReplies(t *testing.T) {
	home := setupCLI(t)
	path := home + "/$(touch ran)"
	mkdir(t, path)
	writeFile(t, ".config/my/dirs", path+"\n")
	stub(t, "fzf", "cat")
	checkEqual(t, runCLI(t, 0, "", "hd", "cd").out, path+"\n")
	checkEqual(t, bashInitRun(t, 0, `cdls() { return 42; }; my hd cd; pwd`), path+"\n")
	checkEqual(t, bashInitRun(t, 0, `editor() { printf '<%s>\n' "$@"; }
EDITOR=editor my vim -- '' $'line\nbreak' '$(touch ran)'`), "<>\n<line\nbreak>\n<$(touch ran)>\n")
	for reply, status := range map[string]string{
		`printf 'touch ran\0' >&3`:         "1",
		`printf 'readline\0changed\0' >&3`: "1",
		`printf 'cd\0/\0' >&3; exit 42`:    "42",
	} {
		stub(t, "reply", reply)
		got := bashInitRun(t, 0, `__my_bin=reply READLINE_LINE=original READLINE_POINT=3
my || printf '%s|%s|%s|%s' "$?" "$PWD" "$READLINE_LINE" "$READLINE_POINT"`)
		checkEqual(t, got, status+"|"+home+"|original|3")
	}
	checkAbsent(t, "ran")
}
