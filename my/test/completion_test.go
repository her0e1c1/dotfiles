package cli_test

import (
	"slices"
	"strings"
	"testing"
)

func checkCompletion(t *testing.T, line, want string) {
	t.Helper()
	choices := bashInitRun(t, 0, `COMP_WORDS=(my "$@")
COMP_CWORD=$#
read -r -a spec <<<"$(complete -p my)"
"${spec[-2]}" my "${COMP_WORDS[COMP_CWORD]}" "${COMP_WORDS[COMP_CWORD - 1]}"
printf '%s\n' "${COMPREPLY[@]}"`, strings.Split(line, " ")...)
	got := strings.Split(strings.TrimSuffix(choices, "\n"), "\n")
	slices.Sort(got)
	if strings.Join(got, " ") != want {
		t.Errorf("Tab after my %q = %q, want %q", line, got, want)
	}
}

func TestCommandCompletion(t *testing.T) {
	setupCLI(t)
	checkCompletion(t, "", "copy docker go grep help history info init open "+
		"port pr proxy replace snippet tmux traefik url watch worktree")
	for commands, actions := range map[string]string{
		"history,h":             "branch command directory file purge repository",
		"history command,hc":    "clean copy edit list pick purge rm",
		"history directory,hd":  "clean copy edit go list purge rm",
		"history file,hf":       "clean copy edit list open purge rm",
		"history repository,hr": "copy go list",
		"history branch,hb":     "copy go list",
		"snippet,s":             "edit new rm",
		"docker,d":              "cd clean copy exec info list logs open purge restart rm shell stop usage",
		"traefik":               "add copy docker doctor list logs open rm run start status stop",
		"watch":                 "worktree",
		"worktree,w,wt":         "clean default go list purge rm",
		"pr":                    "list open",
		"open,o":                "list",
		"port,p,pt":             "cd find info kill list open",
		"tmux,t":                "go list new purge restore rm save",
		"info,i":                "doctor env git ip system tools",
		"info ip,i ip":          "global local",
	} {
		for name := range strings.SplitSeq(commands, ",") {
			checkCompletion(t, name+" ", actions)
		}
	}
}

func TestFlagCompletion(t *testing.T) {
	setupCLI(t)
	for line, want := range map[string]string{
		"watch --her": "--here",
		"co":          "copy", "init ": "bash", "h": "help history", "hc cl": "clean",
		"i ip g": "global", "info ip --j": "--json", "t go --her": "--here", "t --els": "--elsewhere",
		"t go --elsewhere --wor": "--worktree",
		"t --pan":                "--panes", "t go --pan": "--panes", "t list --pan": "--panes",
		"worktree purge --w": "--weeks",
		"wt purge --y":       "--yes", "wt purge --r": "--remote", "hb list --a": "--all", "hb copy git --a": "--all",
		"replace --y": "--yes", "replace *.go s/a/b/ --d": "--dry-run",
		"replace --dry-run *.go s/a/b/ --y": "", "replace -- *.go --d": "",
	} {
		checkCompletion(t, line, want)
	}
	for _, name := range []string{"hc", "hd", "hf"} {
		checkCompletion(t, name+" rm git show --m", "--matching")
		checkCompletion(t, name+" rm --m", "--matching")
		checkCompletion(t, name+" rm -- git --m", "")
	}
	for _, word := range []string{`"git`, "'", "$(touch$IFS./ran)", ";", `""`} {
		checkCompletion(t, "hc rm "+word+" --m", "--matching")
	}
	checkAbsent(t, "ran")
	for _, line := range []string{
		"other", "other ", "hc other", "hc list ", "hc copy git ", "pt kill ", "pt cd ",
		"ip local ", "env ", "go ", "hc list --d", "hd list --d", "hf list --d", "hr list --d", "hb list --d",
	} {
		checkCompletion(t, line, "")
	}
}

func TestBranchCompletion(t *testing.T) {
	setupCLI(t)
	gitRun(t, "init", "-qb", "main")
	gitRun(t, "commit", "-qm", "first", "--allow-empty")
	gitRun(t, "branch", "feat/login")
	gitRun(t, "branch", "fix")
	for line, want := range map[string]string{
		"w go fe": "feat/login", "wt go fe": "feat/login", "w fe": "feat/login",
		"worktree go ": "feat/login fix", "worktree go fix ": "",
	} {
		checkCompletion(t, line, want)
	}
	gitRun(t, "branch", "topic/R&D")
	for _, line := range []string{"topic/", `topic/R\&`} {
		checkCompletion(t, "worktree go "+line, `topic/R\&D`)
	}
}

func TestInfoToolsCompletion(t *testing.T) {
	setupCLI(t)
	for _, line := range []string{"i tools tm", "i tools git tm", "info tools go ssh tm"} {
		checkCompletion(t, line, "tmux")
	}
	checkCompletion(t, "i tools git unknown", "")
	checkContains(t, runCLI(t, 0, "", "__complete", "i", "tools", "git", "").out, "tmux\n", ":4\n")
}

func TestWatchCompletionOffset(t *testing.T) {
	setupCLI(t)
	out := bashInitRun(t, 0, `_command_offset() { printf '%s' "$1"; }
COMP_WORDS=(my watch -n 2 -- git st)
COMP_CWORD=6
__complete_my`)
	checkEqual(t, out, "5")
}
