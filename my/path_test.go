package main

import (
	"strings"
	"testing"
)

func TestPathQuery(t *testing.T) {
	for _, test := range []struct {
		line, prefix, query string
	}{
		{"", "", ""},
		{"--name", "", "--name"},
		{"cp ", "cp ", ""},
		{`cp --from=./my\ fi`, "cp --from=./", "my fi"},
		{`cat a\=b\|c`, "cat ", "a=b|c"},
		{`ls foo\\ next`, `ls foo\\ `, "next"},
		{`ls 報告書\`, "ls ", "報告書"},
		{"cat<file", "cat<", "file"},
		{"ls　日本語", "ls　", "日本語"},
	} {
		prefix, query := pathQuery(test.line)
		if prefix != test.prefix || query != test.query {
			t.Errorf("pathQuery(%q) = %q, %q, want %q, %q", test.line, prefix, query, test.prefix, test.query)
		}
	}
}

func TestReadlinePaths(t *testing.T) {
	setupCLI(t)
	stubPicker(t)
	const readLine = `READLINE_LINE=$1$2 READLINE_POINT=${#1}
my_readline path || :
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
	runCLI(t, 2, "", "path", "--insert", "--", "left", "right")
	bashInitRun(t, 2, "my path --insert left")
}
