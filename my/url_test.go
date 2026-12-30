package main

import (
	"slices"
	"strings"
	"testing"
)

func TestExtractURLs(t *testing.T) {
	for _, tc := range []struct {
		line string
		want []string
	}{
		{"no links here", nil},
		{"file:///etc/hosts javascript:run() ftp://example.com xhttp://bad http:///path https://:8080", nil},
		{"http://bad:port https://bad.example/%ZZ", nil},
		{"[docs](https://example.org/wiki/API_(v2)).", []string{"https://example.org/wiki/API_(v2)"}},
		{"「HTTPS://example.org/日本語?q=a+b%2Fc&x=1#章」", []string{"HTTPS://example.org/日本語?q=a+b%2Fc&x=1#章"}},
		{
			"<http://[::1]> http://localhost:8080?a[]=1, 'https://example.org'",
			[]string{"http://[::1]", "http://localhost:8080?a[]=1", "https://example.org"},
		},
		{"curl \"https://example.org/$(id)?a=b&c=d\"", []string{"https://example.org/$(id)?a=b&c=d"}},
	} {
		if got := extractURLs(tc.line); !slices.Equal(got, tc.want) {
			t.Errorf("extractURLs(%q) = %q, want %q", tc.line, got, tc.want)
		}
	}
}

func TestURLRowsKeepFirstSourceAndProtectFieldBoundaries(t *testing.T) {
	const address = "https://example.org"
	rows, seen := urlRows([]urlEntry{
		{source: "[tmux] a\tb\nc", address: address, preview: "before\n\ttext\x00\x1b\nafter"},
		{source: "[git] abc1234", address: address, preview: "duplicate"},
	})
	want := []string{"[tmux] a b c\t" + address + "\tbefore\n text  \nafter"}
	if !slices.Equal(rows, want) || len(seen) != 1 || !seen[address] {
		t.Errorf("urlRows() = %q, %v", rows, seen)
	}
}

func setupURL(t *testing.T) string {
	t.Helper()
	home := setupCLI(t)
	stubPicker(t)
	stub(t, "pbcopy", `cat >"$HOME/clipboard"`)
	stub(t, "wslview", `printf '%s\n' "$@" >>"$HOME/opened"`)
	stub(t, "tmux", `[[ -n $TMUX ]] || exit 9
case "$*" in
"list-panes -a -F "*) printf '%%1\t30\tapp:0.0\n%%2\t20\tdev:1.0\n' ;;
"capture-pane -p -J -S - -t %1") echo http://localhost:3000 ;;
"capture-pane -p -J -S - -t %2") printf '%s\n' before https://example.org/shared after ;;
*) exit 8 ;;
esac`)
	mkdir(t, "work/sub")
	t.Chdir("work")
	return home
}

func TestURLSources(t *testing.T) {
	home := setupURL(t)
	t.Setenv("TMUX", "local")
	t.Setenv("TMUX_PANE", "%2")
	gitRun(t, "init", "-qb", "main")
	writeFile(t, "a file.md", "https://example.org/shared\n[Docs](https://example.org/guide)\n")
	gitRun(t, "add", "a file.md")
	gitRun(t, "commit", "-qm", "initial")
	gitRun(t, "switch", "-qc", "topic")
	gitRun(t, "commit", "--allow-empty", "-qm", "Changes", "-m", "See https://example.org/old")
	hash := gitRun(t, "rev-parse", "--short", "HEAD")
	gitRun(t, "switch", "-q", "main")
	writeFile(t, "new", "https://example.org/new\n")
	writeFile(t, ".gitignore", "private\n")
	writeFile(t, "private", "https://example.org/private")
	writeFile(t, "binary", "\x00https://example.org/binary")
	t.Chdir("sub")
	writeFile(t, home+"/selection", "\x00http://localhost:3000\x00https://example.org/old\x00")
	got := runCLI(t, 0, "", "url", "--print", "api", "docs")
	checkEqual(t, got.out, "http://localhost:3000\nhttps://example.org/old\n")
	checkAbsent(t, home+"/opened")
	checkContains(t, readFile(t, home+"/args"), "api docs", "--multi", "Tab: select multiple", "Enter: print",
		"--accept-nth=2", "ctrl-y", "--preview")
	var sources []string
	for row := range strings.SplitSeq(readFile(t, home+"/candidates"), "\x00") {
		fields := strings.SplitN(row, "\t", 3)
		if len(fields) != 3 {
			t.Fatalf("bad URL row %q", row)
		}
		sources = append(sources, fields[0]+" "+fields[1])
	}
	checkEqual(t, strings.Join(sources, "\n"), `[tmux] dev:1.0 https://example.org/shared
[tmux] app:0.0 http://localhost:3000
[repo] a file.md:2 https://example.org/guide
[repo] new:1 https://example.org/new
[git] `+hash+" https://example.org/old")
}

func TestURLActions(t *testing.T) {
	home := setupURL(t)
	gitRun(t, "init", "-qb", "main")
	checkContains(t, runCLI(t, 1, "", "url").err, "no HTTP or HTTPS URLs found")
	checkAbsent(t, home+"/args")
	const first, second = "http://localhost:8080/", "https://example.org/?a=$(id)&b=2"
	writeFile(t, "links", first+"\n"+second+"\n")
	writeFile(t, home+"/selection", "\x00"+second+"\x00"+first+"\x00")
	runCLI(t, 0, "", "url")
	checkContains(t, readFile(t, home+"/args"), "Enter: open")
	writeFile(t, home+"/selection", "ctrl-y\x00"+first+"\x00"+second+"\x00")
	runCLI(t, 0, "", "url")
	checkEqual(t, readFile(t, home+"/clipboard"), first+"\n"+second)
	checkEqual(t, readFile(t, home+"/opened"), second+"\n"+first+"\n")
}

func TestURLInvalidSelection(t *testing.T) {
	home := setupURL(t)
	t.Setenv("TMUX", "local")
	checkEqual(t, runCLI(t, 0, "", "url").out, "")
	checkContains(t, readFile(t, home+"/candidates"), "http://localhost:3000")
	const valid = "http://localhost:3000\x00"
	for _, reply := range []string{
		"ctrl-x\x00" + valid, "\x00" + valid + valid,
		"\x00" + valid + "https://unlisted.example/\x00", "ctrl-y\x00" + valid + "https://unlisted.example/\x00",
	} {
		writeFile(t, home+"/selection", reply)
		checkEqual(t, runCLI(t, 1, "", "url").err, "Unexpected selection from fzf.\n")
	}
	checkAbsent(t, home+"/opened", home+"/clipboard")
}
