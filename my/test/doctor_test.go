package cli_test

import (
	"os"
	"os/exec"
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
	t.Setenv("GIT_CONFIG_GLOBAL", home+"/.gitconfig")
	checkContains(t, runCLI(t, 2, "", "doctor", "--fix").err, "unknown flag: --fix")
	checkContains(t, runCLI(t, 1, "", "doctor").out,
		"fzf is missing", "Clipboard unavailable", "Missing global Git user.name", "Missing global Git user.email")

	writeFile(t, ".gitconfig", "[user]\n name = Tester\n email = test@example.org\n")
	stub(t, "fzf", "exit 1")
	stub(t, "pbcopy", "exit 1")
	checkEqual(t, runCLI(t, 0, "", "doctor").out, "✅ fzf, clipboard command and global Git identity available\n")
	if err := os.Rename("bin/pbcopy", "bin/clip.exe"); err != nil {
		t.Fatal(err)
	}
	runCLI(t, 0, "", "doctor")
}
