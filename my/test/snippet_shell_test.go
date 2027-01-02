package cli_test

import (
	"strconv"
	"testing"
)

func TestSnippetShellStreams(t *testing.T) {
	setupCLI(t)
	writeFile(t, snippetPath, `{"favorites":{"streams":{"line":"cat; echo done >&2"}}}`)
	got := runCmd(t, 0, "cd\x00/\x00", "bash", "--noprofile", "--norc", "-ec", `eval "$(my init bash)"; my s streams`)
	checkEqual(t, got.out, "cd\x00/\x00")
	checkEqual(t, got.err, "done\n")
}

func TestSnippetSavedHistory(t *testing.T) {
	setupSnippet(t)
	writeFile(t, "history", "echo saved\n")
	writeFile(t, "steps", "")
	bashInitRun(t, 130, `history -c
history -s 'echo unsaved'
my s`)
	checkEqual(t, readFile(t, "records"), "+ New command\x00History   echo saved")
}

func TestSnippetReadline(t *testing.T) {
	setupSnippet(t)
	for _, tc := range []struct{ steps, want string }{
		{"tab:0", "demo sh --short"},
		{":0\ntext:touch {file}\ntab:0\ntext:file one", "touch 'file one'"},
	} {
		writeFile(t, "steps", tc.steps+"\n")
		got := bashInitRun(t, 0, `_demo() { touch ran; COMPREPLY=(show); }
complete -F _demo demo
export READLINE_LINE="demo sh --short" READLINE_POINT=7
my snippet --insert || exit
printf '%s\n%s' "$READLINE_LINE" "$READLINE_POINT"`)
		checkEqual(t, readFile(t, "steps"), "")
		checkEqual(t, got, tc.want+"\n"+strconv.Itoa(len(tc.want)))
	}
	checkAbsent(t, "ran", "file one")
}
