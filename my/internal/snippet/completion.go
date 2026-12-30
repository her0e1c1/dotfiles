package snippet

import (
	"cmp"
	"context"
	"os"
	"os/exec"
	"path/filepath"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/lines"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"mvdan.cc/sh/v3/syntax"
)

func completeLine(ctx context.Context, line string) (string, error) {
	before, prefix, ok := completionWord(line)
	if !ok {
		return line, nil
	}
	choices := candidates(ctx, strings.Fields(before), prefix)
	if len(choices) == 0 {
		return line, nil
	}
	picked, err := fzf.Pick(ctx, choices, "Complete", nil, "--no-multi")
	if fzf.Canceled(err) {
		return line, nil
	}
	if err != nil {
		return "", err
	}
	return before + quoteWord(picked[0]), nil
}

func completionWord(line string) (string, string, bool) {
	if strings.Trim(line, " \t") == "" {
		return line, "", true
	}
	file, err := syntax.NewParser().Parse(strings.NewReader(line), "")
	if err != nil || len(file.Stmts) != 1 {
		return "", "", false
	}
	call, ok := file.Stmts[0].Cmd.(*syntax.CallExpr)
	if !ok || len(call.Args) == 0 {
		return "", "", false
	}
	last := call.Args[len(call.Args)-1]
	if tail := line[last.End().Offset():]; tail != "" {
		return line, "", strings.Trim(tail, " \t") == ""
	}
	start := int(last.Pos().Offset())
	values := argumentValues("", line[start:], start)
	if len(values) != 1 || values[0].start != start {
		return "", "", false
	}
	return line[:start], values[0].value, true
}

func candidates(ctx context.Context, words []string, prefix string) []string {
	if len(words) == 0 && !strings.Contains(prefix, "/") {
		return executables(prefix)
	}
	if len(words) == 2 && words[0] == "git" && (words[1] == "switch" || words[1] == "checkout") {
		out, err := process.QuietOutput(ctx, "git", "for-each-ref", "--format=%(refname:lstrip=2)", "refs/heads/")
		if err == nil {
			return slices.DeleteFunc(strings.Split(out, "\n"), func(name string) bool {
				return name == "" || !strings.HasPrefix(name, prefix)
			})
		}
	}
	return pathCandidates(prefix)
}

func pathCandidates(prefix string) []string {
	dir, base := filepath.Split(prefix)
	entries, err := os.ReadDir(cmp.Or(dir, "."))
	if err != nil {
		return nil
	}
	var paths []string
	for _, entry := range entries {
		if strings.HasPrefix(entry.Name(), base) {
			path := dir + entry.Name()
			if entry.IsDir() {
				path += "/"
			}
			paths = append(paths, path)
		}
	}
	return paths
}

func executables(prefix string) []string {
	var names []string
	for _, dir := range filepath.SplitList(os.Getenv("PATH")) {
		entries, err := os.ReadDir(dir)
		if err != nil {
			continue
		}
		for _, entry := range entries {
			if !strings.HasPrefix(entry.Name(), prefix) || entry.IsDir() {
				continue
			}
			if _, err := exec.LookPath(filepath.Join(dir, entry.Name())); err == nil {
				names = append(names, entry.Name())
			}
		}
	}
	return lines.Unique(names)
}
