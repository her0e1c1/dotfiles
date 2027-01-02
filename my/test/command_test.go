package cli_test

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"regexp"
	"strings"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"github.com/her0e1c1/dotfiles/my/internal/app"
)

func TestCanceledCommandContext(t *testing.T) {
	bin := t.TempDir()
	for _, name := range []string{"git", "fzf", "rg"} {
		if err := os.Symlink("/usr/bin/false", filepath.Join(bin, name)); err != nil {
			t.Fatal(err)
		}
	}
	t.Setenv("PATH", bin)
	ctx, cancel := context.WithCancel(t.Context())
	cancel()
	for _, args := range [][]string{
		{"worktree", "list"},
		{"worktree", "go"},
		{"open", "list", "--pick"},
		{"grep", "query"},
		{"info", "ip", "local"},
		{"port", "find", "3000"},
		{"proxy", "bastion"},
	} {
		root := app.Command(shell.New(nil))
		root.SetArgs(args)
		if err := root.ExecuteContext(ctx); !errors.Is(err, context.Canceled) {
			t.Errorf("my %v returned %v, want context.Canceled", args, err)
		}
	}
}

func helpText(t *testing.T, words string) string {
	t.Helper()
	var stdout, stderr strings.Builder
	root := app.Command(shell.New(nil))
	root.SetOut(&stdout)
	root.SetErr(&stderr)
	root.SetArgs(strings.Fields(words))
	if err := root.ExecuteContext(t.Context()); err != nil || stderr.Len() != 0 {
		t.Fatalf("my %s: %v %s", words, err, stderr.String())
	}
	return stdout.String()
}

func TestCommandHelp(t *testing.T) {
	root := helpText(t, "--help")
	checkEqual(t, helpText(t, ""), root)
	checkEqual(t, helpText(t, "help"), root)
	for _, action := range []string{"rm", "clean", "purge"} {
		if !regexp.MustCompile("(?m)^ {2}" + action + " +Remove ").MatchString(root) {
			t.Errorf("missing definition of %s", action)
		}
	}
	for _, pair := range []string{
		"copy cp", "docker d", "info i", "go g", "grep f", "history h",
		"open o", "port p, pt", "proxy px", "replace r", "worktree w, wt",
		"snippet s", "tmux t",
	} {
		name, aliases, _ := strings.Cut(pair, " ")
		checkContains(t, root, "\n  "+name+" ("+aliases+") ")
		for alias := range strings.SplitSeq(aliases, ", ") {
			checkEqual(t, helpText(t, alias+" --help"), helpText(t, name+" --help"))
		}
	}
	for _, name := range []string{"worktree", "hc", "hd", "hf"} {
		if regexp.MustCompile(`(?m)^ {2}(delete|remove) `).MatchString(helpText(t, name+" --help")) {
			t.Errorf("unexpected removal action in %s", name)
		}
	}
}

func TestCommandGroups(t *testing.T) {
	root := helpText(t, "--help")
	if strings.Contains(root, "Additional Commands") {
		t.Errorf("ungrouped commands in\n%s", root)
	}
	groups := `(?s)\nNavigation:\n  .*\nFiles:\n  .*\nServices:\n  .*\nShell and environment:\n  .*\n  help `
	if !regexp.MustCompile(groups).MatchString(root) {
		t.Errorf("missing command groups in\n%s", root)
	}
}

func TestHistoryHelp(t *testing.T) {
	root, history := helpText(t, "--help"), helpText(t, "history")
	checkContains(t, root, "  history ")
	checkEqual(t, helpText(t, "history --help"), history)
	checkEqual(t, helpText(t, "help hc"), helpText(t, "hc --help"))
	for _, tc := range []struct{ kind, shortcut, action string }{
		{"command", "hc", "copy"},
		{"directory", "hd", "go"},
		{"file", "hf", "open"},
		{"repository", "hr", "go"},
		{"branch", "hb", "go"},
	} {
		if strings.Contains(root, "\n  "+tc.shortcut+" ") {
			t.Errorf("visible shortcut %s", tc.shortcut)
		}
		label := tc.kind + " (" + tc.shortcut + ")"
		checkContains(t, root, "\n  history "+label+"\n")
		checkContains(t, history, "\n  "+label+" ")
		for _, name := range []string{"history " + tc.kind, tc.shortcut} {
			checkContains(t, helpText(t, name+" --help"), "my "+name+" [--] [query]",
				"Without an action,", "like "+tc.action+". List prints", "\n  list ")
		}
	}
}

func TestMultiSelectHelp(t *testing.T) {
	const hint = "Tab to select multiple"
	for _, group := range []string{"", "tmux", "docker", "traefik", "worktree", "hc", "hd", "hf"} {
		if !regexp.MustCompile("(?m)^ {2}rm +.*" + hint).MatchString(helpText(t, group+" --help")) {
			t.Errorf("missing rm hint in %s", group)
		}
		if group != "" {
			checkContains(t, helpText(t, group+" rm --help"), hint)
		}
	}
	for parent, name := range map[string]string{"": "url", "open": "list"} {
		if !regexp.MustCompile("(?m)^ {2}" + name + " +.*" + hint).MatchString(helpText(t, parent+" --help")) {
			t.Errorf("missing hint for %s", name)
		}
		checkContains(t, helpText(t, parent+" "+name+" --help"), hint)
	}
	if strings.Contains(helpText(t, "tmux go --help"), hint) {
		t.Error("tmux go advertises multiple selections")
	}
}

func TestCommandShellIsolation(t *testing.T) {
	t.Chdir(t.TempDir())
	if err := os.Mkdir("one two", 0o700); err != nil {
		t.Fatal(err)
	}
	var first, second strings.Builder
	a := app.Command(shell.New(&first))
	b := app.Command(shell.New(&second))
	a.SetArgs([]string{"go", "--ls", "one two"})
	b.SetArgs([]string{"go", "-"})
	if err := a.ExecuteContext(t.Context()); err != nil {
		t.Fatal(err)
	}
	if err := b.ExecuteContext(t.Context()); err != nil {
		t.Fatal(err)
	}
	checkEqual(t, first.String(), "builtin cd -- 'one two' && \"$__my_bin\" --after-cd --ls\n")
	checkEqual(t, second.String(), "builtin cd -- '-'\n")
}

type recordingShell struct {
	shell.Shell

	directory string
}

func (s *recordingShell) ChangeDirectory(_ context.Context, path string) error {
	s.directory = path
	return nil
}

func TestInjectedShell(t *testing.T) {
	sh := &recordingShell{Shell: shell.New(nil), directory: ""}
	root := app.Command(sh)
	dir := t.TempDir()
	root.SetArgs([]string{"go", dir})
	if err := root.ExecuteContext(t.Context()); err != nil {
		t.Fatal(err)
	}
	checkEqual(t, sh.directory, dir)
}
