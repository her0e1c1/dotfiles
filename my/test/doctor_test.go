package cli_test

import (
	"os"
	"os/exec"
	"strings"
	"testing"
)

func TestDoctor(t *testing.T) {
	home := setupCLI(t)
	git, err := exec.LookPath("git")
	if err != nil {
		t.Fatal(err)
	}
	if err := os.Symlink(git, "bin/git"); err != nil {
		t.Fatal(err)
	}
	t.Setenv("PATH", home+"/bin")
	checkContains(t, runCLI(t, 2, "", "info", "doctor", "--fix").err, "unknown flag: --fix")
	checkContains(t, runCLI(t, 1, "", "i", "doctor", "--json").out, `"problems":["fzf is missing`)
	got := runCLI(t, 1, "", "info", "doctor").out
	checkContains(t, got, "❌ fzf is missing from PATH. Used by every picker\n",
		"❌ gh is missing", "❌ pbcopy or clip.exe is missing")
	if strings.Contains(got, "git is missing") {
		t.Error(got)
	}

	for _, tool := range []string{
		"fzf", "rg", "gh", "docker", "tmux", "lsof", "curl", "ssh", "perl", "glow", "csvlens", "pbcopy",
	} {
		stub(t, tool, "exit 1")
	}
	checkEqual(t, runCLI(t, 0, "", "info", "doctor").out, "✅ Every tool that my uses is available\n")
	checkEqual(t, runCLI(t, 0, "", "i", "doctor", "--json").out, "{\"problems\":[]}\n")
	if err := os.Rename("bin/pbcopy", "bin/clip.exe"); err != nil {
		t.Fatal(err)
	}
	runCLI(t, 0, "", "info", "doctor")
}
