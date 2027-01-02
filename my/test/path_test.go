package cli_test

import (
	"strings"
	"testing"
)

func TestReadlinePaths(t *testing.T) {
	setupCLI(t)
	stubPicker(t)
	const readLine = `export READLINE_LINE=$1$2 READLINE_POINT=${#1}
my path --insert || :
printf '%s|%s' "${READLINE_LINE:0:READLINE_POINT}" "${READLINE_LINE:READLINE_POINT}"`
	const left = `cp --from=./my\ fi`
	checkEqual(t, bashInitRun(t, 0, readLine, left, " dest"), left+"| dest")
	const special = "$(touch ran)\nnext"
	writeFile(t, "selection", "my file\x00"+special+"\x00")
	checkEqual(t, bashInitRun(t, 0, readLine, left, " dest"), "cp --from=./my\\ file '"+special+"' | dest")
	checkContains(t, readFile(t, "args"), "--query=my fi", "--multi", "--header",
		"Tab: select multiple", "--tiebreak=pathname,index")
	checkAbsent(t, "ran")
	writeFile(t, "selection", "file\x00")
	checkEqual(t, bashInitRun(t, 0, readLine, "echo 日本語 fi", "\nnext"), "echo 日本語 file |\nnext")
	checkEqual(t, bashInitRun(t, 0, "export LC_ALL=C; "+readLine, "echo 日本語 fi", "next"), "echo 日本語 file |next")
	checkEqual(t, bashInitRun(t, 0, readLine, "", "next"), "file |next")
	for _, name := range []string{"a b(1).txt", "日本語/file", "it's [id]=$x.txt"} {
		writeFile(t, "selection", name+"\x00")
		inserted := bashInitRun(t, 0, readLine, "cat ", "")
		checkEqual(t, bashInitRun(t, 0, readLine, strings.TrimSuffix(inserted, " |"), ""), inserted)
		checkContains(t, readFile(t, "args"), "--query="+name+"\n")
		checkEqual(t, bashInitRun(t, 0, `eval "set -- $1"; printf '%s:%s' "$#" "$2"`,
			strings.TrimSuffix(inserted, "|")), "2:"+name)
	}
}

func TestPathOutput(t *testing.T) {
	setupCLI(t)
	stubPicker(t)
	writeFile(t, "selection", "a\x00b\x00")
	checkEqual(t, runCLI(t, 0, "", "path", "cat x").out, "cat \x00a\x00b\x00")
	runCLI(t, 2, "", "path", "--insert")
	bashInitRun(t, 2, "my path --insert -- left right")
	bashInitRun(t, 1, "unset READLINE_LINE READLINE_POINT; my path --insert")
	t.Setenv("LC_ALL", "C.UTF-8")
	for _, point := range []string{"-1", "bad", "2"} {
		bashInitRun(t, 1, `export READLINE_LINE=日 READLINE_POINT=$1; my path --insert`, point)
	}
}
