package cli_test

import (
	"os"
	"strconv"
	"strings"
	"testing"
)

func TestReplacePreview(t *testing.T) {
	setupCLI(t)
	writeFile(t, "a.txt", "foo\n")
	stub(t, "diff", "exit 2")
	for _, flag := range []string{"", " --dry-run"} {
		result := runCLI(t, 0, "y\n", strings.Fields("replace *.txt s/foo/bar/"+flag)...)
		checkContains(t, result.out, "--- a/a.txt", "+++ b/a.txt", "-foo\n+bar")
		checkEqual(t, result.err, "1 file would change.\n")
	}
	for _, pattern := range []string{"*.txt", "*.md"} {
		checkEqual(t, runCLI(t, 0, "", "replace", pattern, "s/missing/bar/").err, "0 files would change.\n")
	}
	for _, fd := range []int{1, 2} {
		checkWriteFailure(t, "", fd, "replace", "a.txt", "s/foo/bar/", "-y")
	}
	checkEqual(t, readFile(t, "a.txt"), "foo\n")
}

func TestReplaceConfirmation(t *testing.T) {
	setupCLI(t)
	writeFile(t, "a.txt", "foo\n")
	writeFile(t, "b.txt", "foo\n")
	for _, tc := range []struct{ reply, want string }{{"\n", "foo\n"}, {"y\n", "bar\n"}} {
		got := runTTY(t, tc.reply, "replace", "*.txt", "s/foo/bar/")
		const prompt = "Apply changes? [y/N]"
		if strings.Count(got, prompt) != 1 || strings.Count(got, "+bar") != 2 ||
			strings.Index(got, prompt) < strings.LastIndex(got, "+bar") {
			t.Errorf("unexpected confirmation: %q", got)
		}
		for _, path := range []string{"a.txt", "b.txt"} {
			checkEqual(t, readFile(t, path), tc.want)
		}
	}
}

func TestReplaceMatchingFiles(t *testing.T) {
	setupCLI(t)
	gitRun(t, "init", "-q")
	unchanged := map[string]string{
		".gitignore": "ignored.txt\n", "ignored.txt": "foo", "other.md": "foo",
		".hidden.txt": "foo", "binary.txt": "foo\x00bar",
	}
	for name, data := range unchanged {
		writeFile(t, name, data)
	}
	const path = "sub dir/b c.txt"
	writeFile(t, path, "foo+foo")
	runCmd(t, 0, "", "chmod", "+x", path)
	writeFile(t, "a.txt", "foo\n")
	got := runCLI(t, 0, "", "replace", "*.txt", "s/foo/bar/g", "s/bar/baz/g", "-y")
	checkContains(t, got.out, "-foo+foo\n\\ No newline at end of file\n+baz+baz\n\\ No newline at end of file")
	checkEqual(t, readFile(t, path), "baz+baz")
	checkEqual(t, readFile(t, "a.txt"), "baz\n")
	if info, err := os.Stat(path); err != nil || info.Mode()&0o100 == 0 {
		t.Errorf("lost executable bit: %v", err)
	}
	for name, data := range unchanged {
		checkEqual(t, readFile(t, name), data)
	}
}

func TestReplaceSavesPreviewedBytes(t *testing.T) {
	setupCLI(t)
	writeFile(t, "a.txt", "foo\n")
	paths := []string{"src/b.txt", "src/lib/c.txt"}
	for _, path := range paths {
		writeFile(t, path, "foo\n")
	}
	got := runCLI(t, 0, "", "replace", "src/**/*.txt", "--yes", "s/foo/$$/")
	for _, path := range paths {
		content := readFile(t, path)
		if _, err := strconv.Atoi(strings.TrimSpace(content)); err != nil {
			t.Error(err)
		}
		checkContains(t, got.out, "+"+content)
	}
	checkEqual(t, readFile(t, "a.txt"), "foo\n")
	writeFile(t, "u.txt", "いろはあ\nかき\n")
	writeFile(t, "sjis.txt", "\x82\xa0x\n")
	runCLI(t, 0, "", "replace", "u.txt", "s/[あい]/x/g", "s/^.//", "-y")
	runCLI(t, 0, "", "replace", "sjis.txt", "s/x/y/", "-y")
	checkEqual(t, readFile(t, "u.txt"), "ろはx\nき\n")
	checkEqual(t, readFile(t, "sjis.txt"), "\x82\xa0y\n")
}

func TestReplaceErrors(t *testing.T) {
	setupCLI(t)
	checkContains(t, helpText(t, "replace --help"), "my replace FILE_PATTERN ", "--dry-run", "--yes")
	writeFile(t, "a.txt", "foo\n")
	for _, args := range []string{
		"a.txt", "[ s/foo/bar/ -y", "a.txt b.txt s/foo/bar/ -y", "-y a.txt s/foo/bar/ --dry-run",
	} {
		runCLI(t, 2, "", strings.Fields("replace "+args)...)
	}
	writeFile(t, "other", "edited\n")
	for _, tc := range []struct{ program, diagnostic, want string }{
		{"s/foo/[", "my replace: a.txt:", "foo\n"},
		{`s/foo/\x00/`, "binary output", "foo\n"},
		{`s/foo/bar/; rename "other", "a.txt"`, "a.txt changed since it was read", "edited\n"},
	} {
		result := runCLI(t, 1, "", "replace", "a.txt", tc.program, "-y")
		checkContains(t, result.err, tc.diagnostic)
		checkEqual(t, result.out, "")
		checkEqual(t, readFile(t, "a.txt"), tc.want)
	}
}
