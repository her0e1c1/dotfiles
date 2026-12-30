package cli_test

import (
	"slices"
	"strconv"
	"strings"
	"testing"
)

func setupSnippet(t *testing.T) {
	t.Helper()
	home := setupCLI(t)
	t.Setenv("HISTFILE", home+"/history")
	stub(t, "fzf", `[[ ! -e /dev/fd/5 && ! -e /dev/fd/6 ]] || exit 9
printf '%s\n' "$@" >>seen
tee records | tr '\0' '\n' >>seen
echo >>seen
IFS=: read -r key value <steps || exit 130
sed '1d' steps >rest && mv rest steps
rows=()
while IFS= read -r -d "" row || [[ -n $row ]]; do rows+=("$row"); done <records
case "$key" in
complete) printf '%s\0tab\0 \0' "$value";;
accept) for arg; do
  if [[ $arg == --query=* ]]; then printf '%s\0\0 \0' "${arg#--query=}"; fi
done;;
cancel) exit 130;;
text) printf '%s\0\0 \0' "$value";;
ref) printf '%s\0ctrl-v\0 \0' "$value";;
name) printf '\0%s\0' "$value";;
pick) for i in $value; do printf '%s\0' "${rows[i]}"; done;;
field) head -n 1 records;;
*) printf '%s\0%s\0' "$key" "${rows[value]}";;
esac`)
}

func editFavorite(t *testing.T, args string, steps ...string) string {
	t.Helper()
	writeFile(t, "steps", strings.Join(steps, "\n")+"\n")
	result := runCLI(t, 0, "", strings.Fields("s "+args)...)
	checkEqual(t, readFile(t, "steps"), "")
	return result.out
}

func TestSnippetSaveHistory(t *testing.T) {
	setupSnippet(t)
	writeFile(t, "history", "printf %s hello >result\n")
	editFavorite(t, "", "ctrl-s:1", "text:greet")
	checkAbsent(t, "result")
	runCLI(t, 0, "", "s", "greet")
	checkEqual(t, readFile(t, "result"), "hello")
	writeFile(t, "result", "old")
	editFavorite(t, "", ":0")
	checkEqual(t, readFile(t, "result"), "hello")
}

func TestSnippetHistoryFile(t *testing.T) {
	setupSnippet(t)
	writeFile(t, "steps", "")
	runCLI(t, 130, "", "s")
	checkEqual(t, readFile(t, "records"), "+ New command")
	writeFile(t, "history", "#1\necho one\n#2\necho two\necho three\n#3\necho one\n")
	runCLI(t, 130, "", "s")
	checkEqual(t, readFile(t, "records"), "+ New command\x00History   echo one\x00History   echo two\necho three")
}

func TestSnippetLiteralArguments(t *testing.T) {
	setupSnippet(t)
	writeFile(t, "steps", "ctrl-x:0\ntext:two words\ntext:stg\ntext:message\n")
	got := runCLI(t, 0, "", "s", "new", "printf", `<%s>\n`, "hello {name}", "it's {name} in {env}", "${env} {env}")
	checkEqual(t, got.out, "<hello two words>\n<it's two words in stg>\n<${env} stg>\n")
	checkEqual(t, runCLI(t, 0, "", "s", "message").out, got.out)
	checkEqual(t, readFile(t, "steps"), "")
}

func TestSnippetExtract(t *testing.T) {
	setupSnippet(t)
	writeFile(t, "history", "echo build-trigger api --substitutions=_ENV=dev,_TAG=v1\n")
	checkEqual(t, editFavorite(t, "", ":1", "ctrl-t:0", "pick:2 3", "text:tag", "text:env", "ctrl-s:0", "text:deploy"), "")
	checkEqual(t, loadTestSnippets(t).Favorites["deploy"].Line,
		"echo build-trigger api --substitutions=_ENV={env},_TAG={tag}")
	checkEqual(t, editFavorite(t, "", "ctrl-e:0", ":1", "pick:1", "text:v2", "ctrl-r:0"),
		"build-trigger api --substitutions=_ENV=dev,_TAG=v2\n")
	checkEqual(t, runCLI(t, 0, "", "s", "deploy").out, "build-trigger api --substitutions=_ENV=dev,_TAG=v1\n")
	got := loadTestSnippets(t).Commands["echo build-trigger api"].Recent["tag"]
	if !slices.Equal(got, []string{"v1", "v2"}) {
		t.Errorf("recent tags = %q", got)
	}
}

func TestSnippetRejectsMultipleFieldValues(t *testing.T) {
	setupSnippet(t)
	writeFile(t, "steps", "ctrl-d:0\ntext:dev|stg\npick:0 1\n")
	result := runCLI(t, 1, "", "s", "new", "echo", "{env}")
	checkEqual(t, result.err, "Unexpected selection from fzf.\n")
}

func TestSnippetSharedSources(t *testing.T) {
	setupSnippet(t)
	writeFile(t, "dev", "dev-pod\n")
	writeFile(t, "stg", "stg-pod\n")
	got := editFavorite(t, "new echo logs {env} {pod} {tail}",
		"ctrl-d:0", "text:dev|stg", "pick:0", "ctrl-d:1", "ref:$(cat ./", "field:0", "text:$(cat ./{env} | fzf)",
		"pick:0", "ctrl-d:2", "text:short|long", "pick:1", "ctrl-x:0", "text:logs")
	checkEqual(t, got, "logs dev dev-pod long\n")
	checkContains(t, readFile(t, "seen"), "--query=$(cat ./{env}\n")
	checkEqual(t, editFavorite(t, "edit logs", ":0", "pick:1", "ctrl-r:0", "pick:0"), "logs stg stg-pod long\n")
	checkEqual(t, runCLI(t, 0, "", "s", "logs").out, got)
	editFavorite(t, "new echo logs", "ctrl-s:0", "pick:1", "pick:0", "pick:1", "text:other")
	checkEqual(t, runCLI(t, 0, "", "s", "other").out, "logs stg stg-pod short\n")
}

func TestSnippetDynamicParent(t *testing.T) {
	setupSnippet(t)
	writeFile(t, "secret", "dev-pod\n")
	writeFile(t, "stg", "stg-pod\n")
	writeFile(t, "current", "secret\n")
	got := editFavorite(t, "new echo logs {env} {pod}", "ctrl-d:0", "text:$(cat current)",
		"ctrl-d:1", "text:$(echo fetched >>calls; cat ./{env} | fzf)", "pick:0", "ctrl-x:0", "text:logs")
	checkEqual(t, got, "logs secret dev-pod\n")
	if strings.Contains(readFile(t, snippetPath), "secret") {
		t.Fatal("saved a dynamic value")
	}
	checkEqual(t, runCLI(t, 0, "", "s", "logs").out, got)
	writeFile(t, "current", "stg\n")
	failure := runCLI(t, 1, "", "s", "logs")
	checkContains(t, failure.err, "my s edit")
	checkEqual(t, failure.out, "")
	checkEqual(t, readFile(t, "calls"), "fetched\n")
	editFavorite(t, "edit logs", "ctrl-s:0", "pick:0", "text:logs")
	checkEqual(t, runCLI(t, 0, "", "s", "logs").out, "logs stg stg-pod\n")
}

func setupStaticLogs(t *testing.T) {
	t.Helper()
	setupSnippet(t)
	writeFile(t, "dev", "dev-pod\n")
	writeFile(t, "stg", "stg-pod\n")
	editFavorite(t, "new echo logs {env} {pod}", "ctrl-d:0", "text:dev|stg", "pick:0",
		"ctrl-d:1", "text:$(cat ./{env} | fzf)", "pick:0", "ctrl-s:0", "text:logs")
}

func TestSnippetParentBecomesDynamic(t *testing.T) {
	setupStaticLogs(t)
	editFavorite(t, "new echo logs", "ctrl-s:0", "pick:0", "pick:0", "text:other")
	writeFile(t, "current", "stg\n")
	got := editFavorite(t, "edit logs", "ctrl-d:0", "text:$(cat current)", "ctrl-x:0", "pick:0", "text:logs")
	checkEqual(t, got, "logs stg stg-pod\n")
	writeFile(t, "current", "dev\n")
	failure := runCLI(t, 1, "", "s", "other")
	checkContains(t, failure.err, "my s edit")
	checkEqual(t, failure.out, "")
}

func TestSnippetParentExtraction(t *testing.T) {
	setupStaticLogs(t)
	got := editFavorite(t, "edit logs", "ctrl-e:0", "text:echo logs stg {pod}", "ctrl-t:0",
		"pick:1", "text:env", "ctrl-x:0", "pick:0", "text:logs")
	checkEqual(t, got, "logs stg stg-pod\n")
	checkEqual(t, runCLI(t, 0, "", "s", "logs").out, got)
}

func TestSnippetNewDependency(t *testing.T) {
	setupSnippet(t)
	editFavorite(t, "new echo logs {env} {cluster} {pod}", "ctrl-d:0", "text:$(echo dev)",
		"ctrl-d:1", "text:$(echo {env}-cluster | fzf)", "pick:0",
		"ctrl-d:2", "text:$(echo original | fzf)", "pick:0", "ctrl-s:0", "text:first")
	editFavorite(t, "new echo logs", "ctrl-s:0", "pick:0", "pick:0", "text:second")
	editFavorite(t, "edit first", "ctrl-d:2", "text:$(echo {env}-pod | fzf)", "pick:0", "ctrl-s:0", "text:first")
	checkContains(t, runCLI(t, 1, "", "s", "second").err, "{pod}", "my s edit")
	checkEqual(t, editFavorite(t, "edit second", "ctrl-r:0", "pick:0"), "logs dev dev-cluster dev-pod\n")
}

func TestSnippetReorderParents(t *testing.T) {
	setupSnippet(t)
	editFavorite(t, "new echo logs {env} {app} {pod}", "ctrl-d:2", "text:$(echo {env}-{app} | fzf)",
		"text:dev", "text:api", "pick:0", "ctrl-s:0", "text:logs")
	got := editFavorite(t, "edit logs", "ctrl-e:0", "text:echo logs {app} {env} {pod}", "ctrl-r:0")
	checkEqual(t, got, "logs api dev dev-api\n")
}

func TestSnippetCorrectSource(t *testing.T) {
	setupSnippet(t)
	editFavorite(t, "new echo {test}", "ctrl-d:0", "text:$(bad",
		"text:$(touch fetched; echo value)", "ctrl-s:0", "text:show")
	checkAbsent(t, "fetched")
	checkEqual(t, runCLI(t, 0, "", "s", "show").out, "value\n")
	if !exists(t, "fetched") {
		t.Fatal("never ran dynamic source")
	}
}

func TestSnippetCompletion(t *testing.T) {
	setupSnippet(t)
	stub(t, "demo-tool", "touch ran")
	writeFile(t, "bin/demo-plain", "")
	writeFile(t, "a file", "content")
	newGitRepo(t, ".", "main")
	gitRun(t, "branch", "feature/topic")
	for i, tc := range []struct{ query, want string }{
		{"demo-", "demo-tool"},
		{"cat ./a", "cat './a file'"},
		{"git switch fe", "git switch feature/topic"},
		{"git checkout ", "git checkout feature/topic"},
	} {
		name := "sample" + strconv.Itoa(i)
		editFavorite(t, "new", "ctrl-e:0", "complete:"+tc.query, "pick:0", "accept:", "ctrl-s:0", "text:"+name)
		checkEqual(t, loadTestSnippets(t).Favorites[name].Line, tc.want)
	}
	checkAbsent(t, "ran")
}

func TestSnippetCompletionKeepsInput(t *testing.T) {
	setupSnippet(t)
	writeFile(t, "sample", "")
	editFavorite(t, "new", "ctrl-e:0", "complete:cat sam", "cancel:", "accept:", "ctrl-s:0", "text:sample")
	checkEqual(t, loadTestSnippets(t).Favorites["sample"].Line, "cat sam")
	editFavorite(t, "new", "ctrl-e:0", "complete:echo $(touch ran)", "accept:", "ctrl-s:0", "text:literal")
	checkEqual(t, loadTestSnippets(t).Favorites["literal"].Line, "echo $(touch ran)")
	checkAbsent(t, "ran")
}
