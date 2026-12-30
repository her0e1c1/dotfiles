package main

import (
	"errors"
	"os"
	"slices"
	"strings"
	"sync"
	"testing"
)

func TestLiveCommands(t *testing.T) {
	got := liveCommands("   98  echo 日本語\n   99* git status\n  100  42 items\n  101  echo 日本語\n")
	want := []string{"echo 日本語", "42 items", "git status"}
	if !slices.Equal(got, want) {
		t.Fatalf("got %q, want %q", got, want)
	}
}

func TestHistoryPurgeAfterConcurrentWrite(t *testing.T) {
	const original = "plain\n#1\necho one\necho two\n"
	const path = "commands"
	t.Chdir(t.TempDir())
	t.Setenv("HISTFILE", path)
	writeFile(t, path, original)
	files, preview, err := historyPurgeTargets([]history{bashCommands})
	if err != nil || len(files) != 1 || !strings.Contains(preview, "2 entries") {
		t.Fatalf("preview = %q, %v", preview, err)
	}
	for _, test := range []struct {
		name, changed, want string
		err                 error
	}{
		{"appended", original + "#2\nnew\n", "#2\nnew\n", nil},
		{"edited", "replacement\n", "replacement\n", errChanged},
	} {
		t.Run(test.name, func(t *testing.T) {
			writeFile(t, path, test.changed)
			if err := files[0].rewrite(""); !errors.Is(err, test.err) {
				t.Errorf("purge = %v, want %v", err, test.err)
			}
			checkEqual(t, readFile(t, path), test.want)
		})
	}
}

const (
	visitsPath  = ".config/my/dirs"
	openedPath  = ".config/my/files"
	historyPath = "shared history"
	unwanted    = "echo unwanted\n"
)

func setupHistory(t *testing.T) string {
	t.Helper()
	home := setupCLI(t)
	t.Setenv("HISTFILE", home+"/"+historyPath)
	writeFile(t, historyPath, unwanted)
	stubPicker(t)
	stub(t, "pbcopy", `cat >"$HOME/clipboard"`)
	return home
}

func TestHistoryArgs(t *testing.T) {
	home := setupHistory(t)
	for _, name := range []string{
		"command_history", "directory_history", "file_history", "repository_history", "branch_history",
		"ch", "dh", "fh", "rh", "bh",
	} {
		checkContains(t, runCLI(t, 2, "", name, "list").err, `unknown command "`+name+`"`)
	}
	got := runCLI(t, 2, "", "hc", "list", "git", "--oneline")
	checkEqual(t, got.out, "")
	checkContains(t, got.err, "Error: unknown flag: --oneline", "Usage:")
	for _, args := range []string{
		"history list", "other edit", "hc --delete unwanted", "hc edit extra", "hc clean extra",
		"hc list unwanted --delete", "hd list notes --delete", "hf list notes --delete", "hr list work --delete",
		"hb list main --delete",
	} {
		runCLI(t, 2, "y\n", strings.Fields(args)...)
	}
	for _, args := range []string{
		"hc delete", "hc other", "hc open", "hc -- clean", "hc -- purge",
		"history command -- list",
	} {
		words := strings.Fields(args)
		runCLI(t, 130, "", words...)
		checkContains(t, readFile(t, "args"), "\n"+words[len(words)-1]+"\n")
	}
	checkEqual(t, readFile(t, historyPath), unwanted)
	stub(t, "failed editor", "exit 42")
	t.Setenv("EDITOR", home+"/bin/failed editor")
	checkEqual(t, runCLI(t, 42, "", "hc", "edit").err, "")
	t.Setenv("HISTFILE", "")
	checkContains(t, runCLI(t, 1, "", "hc", "edit").err, "HISTFILE")
}

func TestHistoryList(t *testing.T) {
	setupHistory(t)
	const data = "git show a.b\nls\ngit show axb\ngit show a.b\nGit log main\ngit -C repo log main\n" +
		"git log dev\necho Straße\necho STRASSE\necho Straße\necho \xff\n"
	writeFile(t, historyPath, data)
	for _, tc := range []struct {
		terms []string
		want  string
	}{
		{[]string{"show"}, "git show a.b\ngit show axb\n"},
		{[]string{"show", "a.b"}, "git show a.b\n"},
		{[]string{"MAIN", "Git", "LoG"}, "git -C repo log main\nGit log main\n"},
		{[]string{"GIT LOG", "main"}, "Git log main\n"},
		{[]string{"strasse"}, "echo Straße\necho STRASSE\n"},
		{[]string{"ECHO"}, "echo \xff\necho Straße\necho STRASSE\n"},
		{[]string{"missing"}, ""},
	} {
		got := runCLI(t, 0, "y\n", append([]string{"history", "command", "list"}, tc.terms...)...)
		checkEqual(t, got.out, tc.want)
	}
	checkEqual(t, readFile(t, historyPath), data)
	checkAbsent(t, "candidates")
}

func TestHistoryColor(t *testing.T) {
	setupHistory(t)
	t.Setenv("TERM", "xterm-256color")
	t.Setenv("NO_COLOR", "")
	const line = "Git Log a.b axb A.B\n"
	writeFile(t, historyPath, line)
	checkEqual(t, runTTY(t, "", "hc", "list", "a.b", "git log"),
		"\x1b[1;33mGit Log\x1b[0m \x1b[1;33ma.b\x1b[0m axb \x1b[1;33mA.B\x1b[0m\n")
	checkEqual(t, runCLI(t, 0, "", "hc", "list", "a.b", "git log").out, line)
	checkEqual(t, runTTY(t, "", "hc", "list"), line)
	t.Setenv("NO_COLOR", "1")
	checkEqual(t, runTTY(t, "", "hc", "list", "Git"), line)
	t.Setenv("TERM", "dumb")
	t.Setenv("NO_COLOR", "")
	checkEqual(t, runTTY(t, "", "hc", "list", "Git"), line)
	t.Setenv("TERM", "xterm")
	writeFile(t, historyPath, "echo Keep\necho Drop\necho Drop\n")
	checkContains(t, runTTY(t, "y\n", "hc", "rm", "--all", "drop"),
		"echo \x1b[1;33mDrop\x1b[0m", "2 matching history entries")
	checkEqual(t, readFile(t, historyPath), "echo Keep\n")
}

func TestHistoryRemoveMatches(t *testing.T) {
	setupHistory(t)
	for _, args := range []string{"--all a.b SHOW", "a.b --all SHOW", "a.b SHOW --all"} {
		writeFile(t, historyPath, "git show a.b\ngit show axb\ngit log a.b\nGit Show --stat A.B\ngit show a.b\n")
		got := runCLI(t, 0, "y\n", strings.Fields("hc rm "+args)...)
		checkEqual(t, got.out, "git show a.b\nGit Show --stat A.B\n")
		checkContains(t, got.err, "3 matching history entries")
		checkEqual(t, readFile(t, historyPath), "git show axb\ngit log a.b\n")
	}
	writeFile(t, historyPath, "echo カ\necho カ\u3099\necho ガ\n")
	list := runCLI(t, 0, "", "hc", "list", "ガ")
	checkEqual(t, list.out, "echo ガ\necho カ\u3099\n")
	got := runCLI(t, 0, "y\n", "hc", "rm", "--all", "カ\u3099")
	checkEqual(t, got.out, list.out)
	checkContains(t, got.err, "2 matching history entries")
	checkEqual(t, readFile(t, historyPath), "echo カ\n")
	checkAbsent(t, "candidates")
}

func TestHistoryRemoveConfirmation(t *testing.T) {
	setupHistory(t)
	const data = "echo 日本語\ngit fetch --all\n"
	writeFile(t, historyPath, data)
	checkContains(t, runCLI(t, 2, "y\n", "hc", "rm", "--all").err, "--all needs a search term")
	for _, term := range []string{"   ", "\x97"} {
		runCLI(t, 2, "y\n", "hc", "rm", "--all", term)
	}
	checkEqual(t, runCLI(t, 0, "y\n", "hc", "rm", "--all", "missing").err, "")
	for _, input := range []string{"n\n", "", "y"} {
		runCLI(t, 0, input, "hc", "rm", "--all", "echo")
	}
	for _, fd := range []int{1, 2} {
		checkWriteFailure(t, "y\n", fd, "hc", "rm", "--all", "echo")
	}
	checkAbsent(t, "candidates")
	for _, args := range []string{"-- git --all", "git -- --all"} {
		runCLI(t, 130, "y\n", strings.Fields("hc rm "+args)...)
		checkContains(t, readFile(t, "args"), "\ngit --all\n")
	}
	checkEqual(t, readFile(t, historyPath), data)
	checkEqual(t, runCLI(t, 0, "y\n", "hc", "rm", "--all", "--", "--all").out, "git fetch --all\n")
	checkEqual(t, readFile(t, historyPath), "echo 日本語\n")
}

func TestHistoryRemoveDuringEdit(t *testing.T) {
	setupHistory(t)
	writeFile(t, historyPath, "git show a.b\nls\ngit show axb\ngit show a.b\n")
	stub(t, "fzf", `printf '%s\n' "$@" >args
cat >/dev/null
printf 'echo concurrent\nls\n' >>"$HISTFILE"
printf 'ls\0git show a.b\0'`)
	checkContains(t, runCLI(t, 0, "y\n", "hc", "rm", "git").err, "3 matching history entries")
	checkContains(t, readFile(t, "args"), "--multi\n", "Tab: select multiple", "\ngit\n")
	checkEqual(t, readFile(t, historyPath), "git show axb\necho concurrent\nls\n")
	stub(t, "fzf", `cat >/dev/null
echo other >"$HISTFILE"
printf 'ls\0'`)
	checkContains(t, runCLI(t, 1, "y\n", "hc", "rm").err, "History changed")
	checkEqual(t, readFile(t, historyPath), "other\n")
}

func TestHistoryRemoveMultiline(t *testing.T) {
	setupHistory(t)
	movePath(t, historyPath, "original")
	linkPath(t, "original", historyPath)
	writeFile(t, "original", "#1\necho one\necho two\n\n#2\necho two\n")
	writeFile(t, "selection", "echo one\necho two\n\x00")
	runCLI(t, 0, "", "hc", "copy")
	checkEqual(t, readFile(t, "clipboard"), "echo one\necho two\n")
	for _, input := range []string{"n\n", ""} {
		runCLI(t, 0, input, "hc", "rm")
	}
	runCLI(t, 0, "Y\n", "hc", "rm")
	checkEqual(t, readFile(t, "candidates"), "echo two\x00echo one\necho two\n")
	checkEqual(t, readFile(t, "original"), "#2\necho two\n")
	checkEqual(t, readFile(t, historyPath), readFile(t, "original"))
}

func TestHistoryMixedTimestamps(t *testing.T) {
	setupHistory(t)
	const data = "ls\n#1\necho one\necho two\n"
	writeFile(t, historyPath, data)
	for _, args := range []string{"hc rm", "hc rm --all one", "hc clean"} {
		checkContains(t, runCLI(t, 1, "y\n", strings.Fields(args)...).err, "my hc edit")
	}
	checkEqual(t, readFile(t, historyPath), data)
	checkAbsent(t, "candidates")
}

func TestHistoryPickAndCopy(t *testing.T) {
	setupHistory(t)
	const cmd = "echo $(touch ran) 日本語"
	writeFile(t, historyPath, cmd+"\nls\nmake\necho hello\n"+cmd+"\n")
	writeFile(t, "selection", cmd+"\x00")
	checkEqual(t, runCLI(t, 0, "", "hc", "pick", "touch").out, cmd+"\n")
	checkEqual(t, readFile(t, "candidates"), cmd+"\x00echo hello")
	checkContains(t, readFile(t, "args"), "History > ", "\ntouch\n")
	checkAbsent(t, "clipboard", "ran")
	for _, name := range []string{"hc", "history command", "h command", "hc copy"} {
		writeFile(t, "clipboard", "")
		checkEqual(t, runCLI(t, 0, "", strings.Fields(name+" echo 日本語")...).out, "")
		checkContains(t, readFile(t, "args"), "\necho 日本語\n")
		checkEqual(t, readFile(t, "candidates"), cmd+"\x00echo hello\x00make\x00ls")
		checkEqual(t, readFile(t, "clipboard"), cmd)
	}
	checkAbsent(t, "ran")
}

func TestHistoryLivePick(t *testing.T) {
	setupHistory(t)
	const pick = `history -c
for entry in 'echo 日本語' 'git status' ls make 'go run' 'echo 日本語'; do history -s "$entry"; done
READLINE_LINE='-a query' READLINE_POINT=2
my_readline hc pick --stdin < <(HISTTIMEFORMAT= history) || echo "$?"
printf '%s|%s' "$READLINE_LINE" "$((${#READLINE_LINE} - READLINE_POINT))"`
	checkEqual(t, bashInitRun(t, 0, pick), "130\n-a query|6")
	writeFile(t, "selection", "echo 日本語\x00")
	checkEqual(t, bashInitRun(t, 0, pick), "echo 日本語|0")
	checkEqual(t, readFile(t, "candidates"), "echo 日本語\x00go run\x00git status")
	checkContains(t, readFile(t, "args"), "\n-a query\n")
}

func TestHistoryShellFD(t *testing.T) {
	home := setupHistory(t)
	mkdir(t, "extra")
	stub(t, "fzf", `cat >/dev/null
printf 'cd\0extra\0' 2>/dev/null >&3 || :
printf 'echo unwanted\0'`)
	checkEqual(t, bashInitRun(t, 0, "my hc copy; pwd"), home+"\n")
	checkEqual(t, readFile(t, "clipboard"), "echo unwanted")
}

func TestHistoryShellClean(t *testing.T) {
	setupHistory(t)
	for _, args := range []string{"hc clean --startup=false", "h command clean --"} {
		writeFile(t, historyPath, unwanted)
		bashInitRun(t, 0, `history -s "my $* "; my "$@"`, strings.Fields(args)...)
		checkEqual(t, readFile(t, historyPath), unwanted+"my "+args+"\n")
	}
	writeFile(t, historyPath, unwanted+unwanted)
	bashInitRun(t, 130, `history -s 'echo pending'; my hc -- clean`)
	bashInitRun(t, 2, `history -s 'echo pending'; my hc clean extra`)
	bashInitRun(t, 42, `history() { return 42; }; my hc clean`)
	checkEqual(t, readFile(t, historyPath), unwanted+unwanted)
}

func TestHistoryClean(t *testing.T) {
	setupHistory(t)
	for _, tc := range []struct {
		before, after, message string
		startup                bool
	}{
		{
			"ls\ngit show a.b\nls \ngit show axb\n\nls\t \ngit show a.b \n", "git show axb\n\nls\ngit show a.b\n",
			"3 duplicate", false,
		},
		{" echo  one \t\n\tgit\tstatus\t ", " echo  one\n\tgit\tstatus", "Trimmed", false},
		{"#1\nls\n#2\nls\n#3\nls\n", "#1\nls\n#2\nls\n#3\nls\n", "0 duplicate", true},
		{
			"echo 'a\nend' \necho 'b\nend' \n#1\nls\n#2\necho 'c\nend'\n#3\nls\n",
			"#0\necho 'a\n#0\nend' \n#0\necho 'b\n#0\nend' \n#2\necho 'c\nend'\n#3\nls\n", "1 duplicate", true,
		},
	} {
		args := []string{"hc", "clean"}
		if tc.startup {
			args = append(args, "--startup")
		}
		writeFile(t, historyPath, tc.before)
		checkContains(t, runCLI(t, 0, "", args...).out, tc.message)
		checkEqual(t, readFile(t, historyPath), tc.after)
		before, err := os.Stat(historyPath)
		if err != nil {
			t.Fatal(err)
		}
		checkContains(t, runCLI(t, 0, "", args...).out, "0 duplicate")
		if after, err := os.Stat(historyPath); err != nil || !os.SameFile(before, after) {
			t.Errorf("rewrote unchanged %q: %v", tc.after, err)
		}
	}
}

func TestHistoryConcurrentCleanup(t *testing.T) {
	setupHistory(t)
	writeFile(t, historyPath, strings.Repeat("#1\necho repeat\n", 20000)+"#2\necho unique\n")
	var group sync.WaitGroup
	for range 6 {
		group.Go(func() {
			cmd := myCommand(t.Context(), "hc", "clean", "--startup")
			var diagnostic strings.Builder
			cmd.Stderr = &diagnostic
			if err := cmd.Run(); err != nil || diagnostic.Len() > 0 {
				t.Errorf("clean --startup: %q, %v", diagnostic.String(), err)
			}
		})
	}
	group.Wait()
	checkEqual(t, readFile(t, historyPath), "#1\necho repeat\n#2\necho unique\n")
}
