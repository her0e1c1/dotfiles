package main

import (
	"bufio"
	"bytes"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"regexp"
	"strings"

	"github.com/bmatcuk/doublestar/v4"
	"github.com/spf13/cobra"
	"golang.org/x/term"
)

func replaceCommand() *cobra.Command {
	var yes, dryRun bool
	command := &cobra.Command{
		Use:   "replace FILE_PATTERN SUBSTITUTION...",
		Short: "Preview Perl substitutions across files, then ask before writing",
		Long: `Preview changes, then ask once before writing. A pipe cannot confirm.
Quote globs such as '*.go' or 'src/**/*.ts'. Ignored, hidden and binary files are skipped.
Use trusted Perl substitutions only. Even a preview runs them on each line in order.`,
		Example: `  my replace '*.go' 's/old/new/g' --dry-run
  my replace 'src/**/*.ts' 's/foo/bar/g' 's/Foo/Bar/g' -y`,
		Args: cobra.MatchAll(cobra.MinimumNArgs(2), validReplacement),
		RunE: func(_ *cobra.Command, args []string) error {
			changes, err := previewReplacements(replacementPattern(args[0]), strings.Join(args[1:], ";\n"))
			if err != nil {
				return err
			}
			count := fmt.Sprintf("%d files", len(changes))
			if len(changes) == 1 {
				count = "1 file"
			}
			fmt.Fprintln(os.Stderr, count, "would change.")
			if dryRun || len(changes) == 0 {
				return nil
			}
			if !yes && !confirmReplacement() {
				return nil
			}
			if err := applyReplacements(changes); err != nil {
				return err
			}
			fmt.Fprintf(os.Stderr, "Changed %s.\n", count)
			return nil
		},
	}
	command.Flags().BoolVarP(&yes, "yes", "y", false, "Apply after showing the diff without asking")
	command.Flags().BoolVar(&dryRun, "dry-run", false, "Only show the diff")
	command.MarkFlagsMutuallyExclusive("yes", "dry-run")
	return command
}

func validReplacement(_ *cobra.Command, args []string) error {
	pattern := replacementPattern(args[0])
	if pattern == "" || !doublestar.ValidatePattern(pattern) {
		return fmt.Errorf("invalid file pattern %q", args[0])
	}
	for _, sub := range args[1:] {
		if !substitutionStart.MatchString(sub) {
			return errors.New("expected a Perl substitution such as 's/foo/bar/g'. Quote the file pattern")
		}
	}
	return nil
}

func confirmReplacement() bool {
	// Only ask when both the diff and prompt are visible and the answer is typed.
	for _, f := range []*os.File{os.Stdin, os.Stdout, os.Stderr} {
		if !term.IsTerminal(int(f.Fd())) {
			return false
		}
	}
	fmt.Fprint(os.Stderr, "Apply changes? [y/N] ")
	line, err := bufio.NewReader(os.Stdin).ReadString('\n')
	return err == nil && strings.EqualFold(strings.TrimSpace(line), "y")
}

// Catch extra filenames from an unquoted glob. Perl parses the expression itself.
var substitutionStart = regexp.MustCompile(`^s[^[:alnum:]_]`)

// A literal name or a path is relative to the working directory. Bare globs
// match basenames at every depth. A leading ./ anchors a glob to this directory.
func replacementPattern(pattern string) string {
	if !strings.Contains(pattern, "/") && strings.ContainsAny(pattern, "*?[{") {
		return "**/" + pattern
	}
	return strings.TrimPrefix(pattern, "./")
}

type replacement struct {
	path     string
	original []byte
	updated  string
}

func previewReplacements(pattern, program string) ([]replacement, error) {
	// A positive rg --glob overrides .gitignore. Filter the paths only after
	// discovery and exclude hidden paths even if an ignore file whitelists them.
	files, err := output("rg", "--no-config", "--files", "--null", "--no-require-git", "-g", "!**/.*")
	if err != nil {
		if exit, ok := err.(*exec.ExitError); ok && exit.ExitCode() == 1 {
			return nil, nil
		}
		return nil, err
	}
	var changes []replacement
	for path := range strings.SplitSeq(files, "\x00") {
		if path == "" || !doublestar.MatchUnvalidated(pattern, path) {
			continue
		}
		original, err := os.ReadFile(path)
		if err != nil {
			return nil, err
		}
		if bytes.IndexByte(original, 0) >= 0 {
			continue
		}
		// Feed the snapshot on stdin so Perl never interprets a filename as an
		// option. Keep the exact output, including a missing final newline.
		perl := exec.Command("perl", "-pE", program)
		perl.Stdin, perl.Stderr = bytes.NewReader(original), os.Stderr
		updated, err := perl.Output()
		if err != nil {
			return nil, fmt.Errorf("my replace: %s: %w", path, err)
		}
		if bytes.Equal(original, updated) {
			continue
		}
		if bytes.IndexByte(updated, 0) >= 0 {
			return nil, fmt.Errorf("my replace: %s: cannot preview binary output", path)
		}
		diff := exec.Command("diff", "-u", "--label", "a/"+path, "--label", "b/"+path, "./"+path, "-")
		diff.Stdin, diff.Stdout, diff.Stderr = bytes.NewReader(updated), os.Stdout, os.Stderr
		// Only status 1 means diff actually displayed a difference.
		err = diff.Run()
		if err == nil {
			return nil, fmt.Errorf("my replace: %s changed during preview", path)
		}
		if exit, ok := err.(*exec.ExitError); !ok || exit.ExitCode() != 1 {
			return nil, err
		}
		changes = append(changes, replacement{path, original, string(updated)})
	}
	return changes, nil
}

func applyReplacements(changes []replacement) error {
	// Catch edits made during confirmation before writing even the first file.
	// replaceFile checks each snapshot again just before renaming it.
	for _, change := range changes {
		if err := checkContents(change.path, change.original); err != nil {
			return err
		}
	}
	for i, change := range changes {
		info, err := os.Lstat(change.path)
		if err != nil {
			return err
		}
		if !info.Mode().IsRegular() {
			return fmt.Errorf("my replace: %s is no longer a regular file", change.path)
		}
		if err := replaceFile(change.path, change.updated, change.original, info.Mode().Perm()); err != nil {
			return fmt.Errorf("my replace: applied %d of %d files: %w", i, len(changes), err)
		}
	}
	return nil
}
