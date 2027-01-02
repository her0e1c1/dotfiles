package cli_test

import (
	"os"
	"testing"
)

func TestOpenDirectoryAndListName(t *testing.T) {
	setupCLI(t)
	t.Setenv("EDITOR", "record")
	stub(t, "record", `printf '%s\n' "$@"`)
	mkdir(t, "-dir.md")
	checkEqual(t, runCLI(t, 0, "", "open", "--", "-dir.md").out, "./-dir.md\n")
	runCLI(t, 1, "", "open", ".", "3")
	checkAbsent(t, ".config/my/files")
	writeFile(t, "list", "")
	checkEqual(t, runCLI(t, 0, "", "open", "--", "list").out, "list\n")
}

func TestOpenByExtension(t *testing.T) {
	home := setupCLI(t)
	t.Setenv("EDITOR", "record")
	stub(t, "record", `printf '%s\n' editor "$@"`)
	stub(t, "tput", "echo 80")
	for _, name := range []string{"glow", "csvlens", "lha", "unarj", "uncompress", "open", "xdg-open", "wslview"} {
		stub(t, name, `printf '%s\n' "${0##*/}" "$@"`)
	}
	for _, tc := range []struct{ file, want string }{
		{"note.MD", "glow\n--tui\n--width\n80\n--\nnote.MD\n"},
		{"note.markdown", "glow\n--tui\n--width\n80\n--\nnote.markdown\n"},
		{"-data.csv", "csvlens\n--\n-data.csv\n"},
		{"data.tsv", "csvlens\n--tab-separated\n--\ndata.tsv\n"},
		{"old.lzh", "lha\ne\n./old.lzh\n"},
		{"old.arj", "unarj\nx\n./old.arj\n"},
		{"old.Z", "uncompress\n./old.Z\n"},
		{"main.go", "editor\nmain.go\n"},
	} {
		writeFile(t, tc.file, "")
		checkEqual(t, runCLI(t, 0, "", "open", "--", tc.file).out, tc.want)
	}
	writeFile(t, "data.csv", "")
	checkEqual(t, runCLI(t, 0, "", "open", "--edit", "data.csv").out, "editor\ndata.csv\n")
	checkEqual(t, runCLI(t, 0, "", "open", "note.MD", "3").out, "editor\nnote.MD\n+3\n")
	runCLI(t, 1, "", "open", "missing.md")
	runCLI(t, 1, "", "open", "missing.zip")
	if err := os.Remove(".config/my/files"); err != nil {
		t.Fatal(err)
	}
	writeFile(t, "photo.PNG", "")
	for _, file := range []string{"photo.PNG", "old.lzh"} {
		runCLI(t, 0, "", "open", file)
	}
	checkAbsent(t, ".config/my/files")
	runCLI(t, 0, "", "open", "data.csv")
	checkEqual(t, readFile(t, ".config/my/files"), home+"/data.csv\n")
	stub(t, "fzf", "head -n 1")
	checkEqual(t, runCLI(t, 0, "", "open").out, "csvlens\n--\n"+home+"/data.csv\n")
	checkEqual(t, runCLI(t, 0, "", "open", "--edit").out, "editor\n"+home+"/data.csv\n")
}

func TestOpenCandidates(t *testing.T) {
	home := setupCLI(t)
	t.Setenv("EDITOR", "true")
	mkdir(t, ".git")
	mkdir(t, "sub")
	for _, name := range []string{"old", "sub/new", ".hidden", "skipped"} {
		writeFile(t, name, "")
	}
	writeFile(t, ".gitignore", "skipped\n")
	writeFile(t, ".config/my/files", home+"/old\n")
	stub(t, "fzf", "tee .candidates | head -n 1")
	runCLI(t, 0, "", "open")
	want := home + "/old\nbin/\nbin/fzf\nbin/my\nsub/\nsub/new\n"
	checkEqual(t, readFile(t, ".candidates"), want)
	checkEqual(t, runCLI(t, 0, "", "open", "list").out, want)
	stub(t, "fzf", "grep -x sub/")
	t.Setenv("EDITOR", "echo")
	checkEqual(t, runCLI(t, 0, "", "open").out, "sub/\n")
}

func TestOpenExtractsArchives(t *testing.T) {
	setupCLI(t)
	writeFile(t, "note", "hello\n")
	for _, tc := range []struct {
		archive string
		create  []string
	}{
		{"-note.tar", []string{"tar", "cf", "./-note.tar", "note"}},
		{"note:1.tar.gz", []string{"tar", "czf", "./note:1.tar.gz", "note"}},
		{"note.tgz", []string{"tar", "czf", "note.tgz", "note"}},
		{"note.tar.xz", []string{"tar", "cJf", "note.tar.xz", "note"}},
		{"note.tar.bz2", []string{"tar", "cjf", "note.tar.bz2", "note"}},
		{"note.zip", []string{"zip", "-q", "note.zip", "note"}},
		{"note.gz", []string{"gzip", "-k", "note"}},
		{"note.bz2", []string{"bzip2", "-k", "note"}},
	} {
		runCmd(t, 0, "", tc.create[0], tc.create[1:]...)
		if err := os.Remove("note"); err != nil {
			t.Fatal(err)
		}
		runCLI(t, 0, "", "open", "--", tc.archive)
		checkEqual(t, readFile(t, "note"), "hello\n")
		if err := os.Remove(tc.archive); err != nil {
			t.Fatalf("%s was not kept: %v", tc.archive, err)
		}
	}
}

func TestOpenServesHTML(t *testing.T) {
	home := setupBrowser(t)
	writeFile(t, "page.HTML", "<p>served</p>")
	address, _ := startServer(t, "open", "page.HTML")
	checkContains(t, address, "/page.HTML")
	checkEqual(t, readFile(t, ".config/my/files"), home+"/page.HTML\n")
}
