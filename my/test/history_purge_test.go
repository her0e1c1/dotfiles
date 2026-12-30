package cli_test

import (
	"strings"
	"testing"
)

func TestHistoryPurge(t *testing.T) {
	home := setupHistory(t)
	newGitRepo(t, ".", "main")
	gitRun(t, "switch", "-qc", "topic")
	before := gitRun(t, "reflog", "show", "--all")
	writeFile(t, "confidential/note", "keep")
	writeFile(t, visitsPath, home+"/confidential\n")
	writeFile(t, ".config/my/session", home+"/confidential\n")
	writeFile(t, openedPath, home+"/confidential/note\n")
	writeFile(t, historyPath, "#1\necho secret\necho extra\n#2\necho secret\n#3\necho secret\n")
	result := runCLI(t, 0, "Y\n", "history", "purge")
	checkEqual(t, result.out, "")
	checkContains(t, result.err, "command  3 entries")
	if strings.Count(result.err, "[y/N]") != 1 || strings.Contains(result.err, "secret") ||
		strings.Contains(result.err, "confidential") {
		t.Errorf("unexpected preview %q", result.err)
	}
	for _, file := range []string{visitsPath, openedPath, historyPath} {
		checkContains(t, result.err, home+"/"+file)
		checkEqual(t, readFile(t, file), "")
	}
	checkAbsent(t, "candidates")
	checkEqual(t, readFile(t, "confidential/note"), "keep")
	checkEqual(t, readFile(t, ".config/my/session"), home+"/confidential\n")
	checkEqual(t, gitRun(t, "reflog", "show", "--all"), before)
}

func TestHistoryPurgeScope(t *testing.T) {
	setupHistory(t)
	writeFile(t, visitsPath, "/work\n")
	writeFile(t, openedPath, "/note\n")
	runCLI(t, 0, "n\n", "h", "purge")
	runCLI(t, 0, "", "history", "purge")
	runCLI(t, 0, "y", "hc", "purge")
	for _, args := range []string{"h purge extra", "hc purge -y", "history purge --yes"} {
		runCLI(t, 2, "y\n", strings.Fields(args)...)
	}
	checkEqual(t, readFile(t, historyPath), unwanted)
	movePath(t, historyPath, "commands")
	linkPath(t, "commands", historyPath)
	runCLI(t, 0, "y\n", "history", "command", "purge")
	checkEqual(t, readFile(t, "commands"), "")
	checkEqual(t, readFile(t, visitsPath), "/work\n")
	writeFile(t, historyPath, unwanted)
	t.Setenv("HISTFILE", "")
	runCLI(t, 0, "y\n", "hd", "purge")
	checkEqual(t, readFile(t, visitsPath), "")
	checkEqual(t, readFile(t, openedPath), "/note\n")
	writeFile(t, visitsPath, "/other\n")
	runCLI(t, 0, "y\n", "history", "file", "purge")
	checkEqual(t, readFile(t, openedPath), "")
	checkEqual(t, readFile(t, visitsPath), "/other\n")
	checkEqual(t, readFile(t, "commands"), unwanted)
}

func TestHistoryPurgeEmpty(t *testing.T) {
	home := setupCLI(t)
	t.Setenv("HISTFILE", home+"/"+historyPath)
	writeFile(t, visitsPath, "")
	for _, args := range []string{"h purge", "history directory purge", "hf purge"} {
		checkEqual(t, runCLI(t, 0, "", strings.Fields(args)...).err, "")
	}
	checkAbsent(t, historyPath, openedPath)
	checkEqual(t, readFile(t, visitsPath), "")
}

func TestHistoryPurgeValidation(t *testing.T) {
	for _, tc := range []struct{ env, command, want string }{
		{"", "history", "No history file"},
		{"HOME", "hd", "HOME"},
		{"HISTFILE", "hc", "HISTFILE"},
		{"HISTFILE", "h", "HISTFILE"},
	} {
		t.Run(tc.command, func(t *testing.T) {
			home := setupHistory(t)
			writeFile(t, visitsPath, "/work\n")
			if tc.env == "" {
				mkdir(t, openedPath)
			} else {
				t.Setenv(tc.env, "")
			}
			result := runCmd(t, 1, "y\n", home+"/bin/my", tc.command, "purge")
			checkContains(t, result.err, tc.want)
			if strings.Contains(result.err, "[y/N]") {
				t.Errorf("asked to purge invalid targets: %s", result.err)
			}
			checkEqual(t, readFile(t, visitsPath), "/work\n")
			checkEqual(t, readFile(t, historyPath), unwanted)
		})
	}
}

func TestHistoryPurgeLiveCommands(t *testing.T) {
	setupHistory(t)
	got := bashInitRun(t, 0, `history -s 'echo unsaved'
my hc purge <<<n
history
my h purge <<<y
history -w first
history -s 'echo new'
my hc purge <<<y
history -w second`)
	checkContains(t, got, "echo unsaved")
	for _, path := range []string{historyPath, "first", "second"} {
		checkEqual(t, readFile(t, path), "")
	}
}
