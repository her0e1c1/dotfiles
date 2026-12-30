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

func TestSnippetLazyCompletion(t *testing.T) {
	setupSnippet(t)
	writeFile(t, "steps", "name:build-trigger\nname:test project\n")
	got := runCmd(t, 130, `eval "$(my init bash)"
_load() { complete -F _cloud cloud; return 124; }
_cloud() {
  [[ $COMP_KEY == 9 && $COMP_POINT == "${#COMP_LINE}" && $1 == cloud && -z $2 ]] || return 1
  case $COMP_CWORD:$3 in
  1:cloud) COMPREPLY=('build-trigger ') ;;
  2:build-trigger) COMPREPLY=('test project') ;;
  '3:test project') COMPREPLY=(--substitutions) ;;
  esac
}
complete -D -F _load
my s new cloud || status=$?
complete -p cloud 2>/dev/null && exit 8
exit "$status"`, "bash", "--noprofile", "--norc")
	checkEqual(t, got.out, "")
	checkEqual(t, got.err, "")
	checkContains(t, readFile(t, "seen"), "--substitutions\n", "cloud build-trigger 'test project'\n")
}

func TestSnippetCompletionSources(t *testing.T) {
	setupSnippet(t)
	checkSnippetInsertion(t, `complete -W '"test project" build' demo`, "demo te", "", ":0\ntab:0", "demo 'test project'")
	checkSnippetInsertion(t, `_load() { complete -W 'show stop' demo; return 124; }
complete -D -F _load`, "demo sh", "", ":0\ntab:0", "demo show")
	checkSnippetInsertion(t, `_demo() { echo ignored; COMPREPLY=('' 'two words'); }
complete -P '-W' -F _demo demo`, "demo ", "", ":0\ntab:0", "demo 'two words'")
	for _, spec := range []string{
		`-W '$(touch ran) unsafe'`, "-W '`touch ran` unsafe'",
		`-W '<(touch ran) unsafe'`, `-W '>(touch ran) unsafe'`, "-F touch",
	} {
		writeFile(t, "steps", "")
		bashInitRun(t, 130, "complete "+spec+" demo\nmy s new demo")
		checkEqual(t, readFile(t, "records"), "+ Edit command\x00+ Make fields from arguments\x00+ Add field")
	}
	checkAbsent(t, "ran", "demo")
}

func TestSnippetLiveHistory(t *testing.T) {
	setupSnippet(t)
	writeFile(t, "history", "#1700000000\n  42  items\n")
	writeFile(t, "steps", "")
	bashInitRun(t, 130, `history -c
history -r "$HISTFILE"
history -s 'echo done'
history -s $'cat <<END >/dev/null\n   42  echo sample\n    2  ??literal\n\nEND'
history -s 'echo done'
my s`)
	checkEqual(t, readFile(t, "records"), "+ New command\x00History   echo done\x00"+
		"History   cat <<END >/dev/null\n   42  echo sample\n    2  ??literal\n\nEND\x00History     42  items")

	bashInitRun(t, 130, "history -c\nmy s")
	checkEqual(t, readFile(t, "records"), "+ New command")
	bashInitRun(t, 130, "my_shell_command() { touch ran; }\nmy s new")
	checkContains(t, readFile(t, "records"), "my_shell_command")
	writeFile(t, "steps", "name:History   demo\n")
	bashInitRun(t, 130, `history -c
history -s demo
demo() { touch ran; }
complete -W 'show deploy' demo
my snippet`)
	checkContains(t, readFile(t, "records"), "show\x00deploy")
	checkAbsent(t, "ran")
}

func checkSnippetInsertion(t *testing.T, setup, left, right, steps, want string) {
	t.Helper()
	writeFile(t, "steps", steps+"\n")
	got := bashInitRun(t, 0, setup+`
READLINE_LINE="$1$2" READLINE_POINT=${#1}
my_readline snippet || exit
printf '%s\n%s' "$READLINE_LINE" "$READLINE_POINT"`, left, right)
	checkEqual(t, readFile(t, "steps"), "")
	checkEqual(t, got, want+"\n"+strconv.Itoa(len(want)))
}

func TestSnippetReadline(t *testing.T) {
	setupSnippet(t)
	for _, tc := range []struct{ left, right, want string }{
		{"demo sh", " --short", "demo show --short"},
		{"demo sh", "ow --short", "demo show --short"},
		{"demo ", "--short", "demo show --short"},
		{`demo  "sh`, `ow"  --short`, "demo  show  --short"},
		{"demo sh", "ow --short | cat", "demo show --short | cat"},
		{"demo x | demo sh", "", "demo x | demo show"},
		{"demo >out sh", "", "demo >out show"},
	} {
		checkSnippetInsertion(t, "complete -W 'show stop' demo", tc.left, tc.right, ":0\ntab:0", tc.want)
	}
	checkSnippetInsertion(t, "demo() { touch ran; }", "", "show --short", "name:demo\ntab:0", "demo show --short")
	checkSnippetInsertion(t, "", "touch ", "file", "ctrl-e:0\ntext:touch {file}\ntab:0\ntext:file one", "touch 'file one'")
	checkSnippetInsertion(t, `_demo() { case $3 in demo) COMPREPLY=(show);; show) COMPREPLY=(--all);; esac; }
complete -F _demo demo`, "demo ", "--short", ":0\n:0\ntab:0", "demo show --all --short")
	checkAbsent(t, "ran", "file one", "out")
}

func TestSnippetCompletionQuoting(t *testing.T) {
	setupSnippet(t)
	const setup = `_demo() { COMPREPLY=('two\ words' 'raw text' '$(touch ran)' 'raw #tag' 'C:\tmp\report'); }
complete -F _demo demo`
	for i, word := range []string{"two words", "raw text", "$(touch ran)", "raw #tag", `C:\tmp\report`} {
		checkSnippetInsertion(t, setup, "demo ", "", ":"+strconv.Itoa(i)+"\ntab:0", "demo '"+word+"'")
	}
	checkAbsent(t, "ran")
	newGitRepo(t, ".", "main")
	gitRun(t, "branch", "topic/R&D")
	checkSnippetInsertion(t, "", "my b cd topic/", "", ":0\ntab:0", "my b cd 'topic/R&D'")
	checkContains(t, readFile(t, "seen"), "topic/R&D\n")
}
