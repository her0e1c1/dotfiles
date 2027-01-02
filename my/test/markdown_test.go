package cli_test

import "testing"

func setupMarkdown(t *testing.T) {
	t.Helper()
	setupCLI(t)
	stub(t, "tput", `[[ $1 == cols ]] && echo 93`)
	stub(t, "glow", `printf '[%s]\n' "$@"`)
	stub(t, "fzf", `printf '[%s]\n' "$@" >&2
cat >candidates
head -n 1 candidates`)
	for file, data := range map[string]string{
		"a Guide.md": "Guide", "b.md": "guide", ".hidden.md": "Guide", "other.txt": "Guide",
	} {
		writeFile(t, file, data)
	}
}

func TestMarkdown(t *testing.T) {
	setupMarkdown(t)
	const glow = "[--tui]\n[--width]\n[93]\n[--]\n"
	writeFile(t, "-notes here.txt", "")
	checkEqual(t, runCLI(t, 0, "", "md", "--", "-notes here.txt").out, glow+"[-notes here.txt]\n")
	checkAbsent(t, "candidates")
	got := runCLI(t, 0, "", "md")
	checkEqual(t, got.err, "[--select-1]\n[--exit-0]\n[--prompt]\n[Markdown > ]\n[--no-multi]\n")
	checkEqual(t, got.out, glow+"[.hidden.md]\n")
	checkEqual(t, readFile(t, "candidates"), ".hidden.md\na Guide.md\nb.md\n")
	runCLI(t, 0, "", "md", "guide")
	checkEqual(t, readFile(t, "candidates"), "a Guide.md\n")
	writeFile(t, "z guide.md", "")
	runCLI(t, 0, "", "md", "guide")
	checkEqual(t, readFile(t, "candidates"), ".hidden.md\na Guide.md\nb.md\nz guide.md\n")
	runCLI(t, 0, "", "md", "G[u]ide$")
	checkEqual(t, readFile(t, "candidates"), ".hidden.md\na Guide.md\n")
}

func TestMarkdownErrors(t *testing.T) {
	setupMarkdown(t)

	got := runCLI(t, 2, "", "md", "--", "a Guide.md", "extra")
	checkContains(t, got.err, "accepts at most 1 arg(s), received 2", "Usage:")
	checkEqual(t, got.out, "")
	checkAbsent(t, "candidates")
	checkEqual(t, runCLI(t, 1, "", "md", "missing").out, "")
	checkEqual(t, runCLI(t, 2, "", "md", "[").out, "")
	stubPicker(t)
	checkEqual(t, runCLI(t, 130, "", "md").out, "")
	mkdir(t, "empty")
	t.Chdir("empty")
	runCLI(t, 2, "", "md", "[")
	checkAbsent(t, "candidates")
}

func TestMarkdownUnreadableFiles(t *testing.T) {
	setupMarkdown(t)
	mkdir(t, "locked")
	writeFile(t, "readme.md", "hello\n")
	denyAccess(t, "locked", "b.md")
	result := runCLI(t, 0, "", "md", "hello")
	checkContains(t, result.out, "[readme.md]")
	checkContains(t, result.err, "locked", "b.md")
	writeFile(t, "topic1.md", "")
	writeFile(t, "topic2.md", "")
	runCLI(t, 0, "", "md", "topic")
	checkEqual(t, readFile(t, "candidates"), "topic1.md\ntopic2.md\n")
}
