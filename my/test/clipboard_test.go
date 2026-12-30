package cli_test

import (
	"testing"
)

func TestClipboard(t *testing.T) {
	bin := setupCLI(t) + "/bin"
	t.Setenv("PATH", bin)
	checkContains(t, runCLI(t, 1, "", "copy").err, "pbcopy", "clip.exe")
	stub(t, "clip.exe", "/bin/cat >clipboard")
	runCLI(t, 0, "A日😀", "copy")
	checkEqual(t, readFile(t, "clipboard"), "A\x00\xe5\x65\x3d\xd8\x00\xde")
	stub(t, "pbcopy", `printf '%s\n' "$@"
/bin/cat >clipboard`)
	const input = "日本語\n\n"
	checkEqual(t, runCLI(t, 0, input, "copy", "--", "-pboard", "find").out, "-pboard\nfind\n")
	checkEqual(t, readFile(t, "clipboard"), input)
	stub(t, "pbcopy", "exit 42")
	runCLI(t, 42, "", "copy")
}
