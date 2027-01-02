package files

import (
	"bytes"
	"context"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"regexp"
	"strings"
	"unicode/utf8"

	"github.com/bmatcuk/doublestar/v4"
	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/rogpeppe/go-internal/diff"
	"github.com/spf13/cobra"
	"golang.org/x/term"
)

func replaceCommand() *cobra.Command {
	const minReplaceArgs = 2
	var yes, dryRun bool
	command := &cobra.Command{
		Use:     "replace FILE_PATTERN SUBSTITUTION...",
		Aliases: []string{"r"},
		Short:   "Preview Perl substitutions across files, then ask before writing",
		Long: `Preview changes, then ask once before writing. A pipe cannot confirm.
Quote globs such as '*.go' or 'src/**/*.ts'. Ignored, hidden and binary files are skipped.
Use trusted Perl substitutions only. Even a preview runs them on each line in order.`,
		Example: `  my replace '*.go' 's/old/new/g' --dry-run
  my replace 'src/**/*.ts' 's/foo/bar/g' 's/Foo/Bar/g' --yes`,
		Args: cobra.MatchAll(cobra.MinimumNArgs(minReplaceArgs), validReplacement),
		RunE: func(cmd *cobra.Command, args []string) error {
			changes, err := previewReplacements(cmd.Context(), replacementPattern(args[0]), strings.Join(args[1:], ";\n"))
			if err != nil {
				return err
			}
			return applyPreview(changes, yes, dryRun)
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

func applyPreview(changes []replacement, yes, dryRun bool) error {
	count := fmt.Sprintf("%d files", len(changes))
	if len(changes) == 1 {
		count = "1 file"
	}
	if _, err := fmt.Fprintln(os.Stderr, count, "would change."); err != nil {
		return err
	}
	if dryRun || len(changes) == 0 {
		return nil
	}
	if !yes {
		ok, err := confirmReplacement()
		if err != nil || !ok {
			return err
		}
	}
	if err := applyReplacements(changes); err != nil {
		return err
	}
	_, err := fmt.Fprintf(os.Stderr, "Changed %s.\n", count)
	return err
}

func confirmReplacement() (bool, error) {
	for _, f := range []*os.File{os.Stdin, os.Stdout, os.Stderr} {
		if !term.IsTerminal(int(f.Fd())) {
			return false, nil
		}
	}
	return process.Confirm("Apply changes? [y/N] ")
}

var substitutionStart = regexp.MustCompile(`^s[^[:alnum:]_]`)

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

func previewReplacements(ctx context.Context, pattern, program string) ([]replacement, error) {
	files, err := process.Output(ctx, "rg", "--no-config", "--files", "--null", "--no-require-git", "-g", "!**/.*")
	if err != nil {
		if exit, ok := errors.AsType[*exec.ExitError](err); ok && exit.ExitCode() == 1 {
			return nil, nil
		}
		return nil, err
	}
	var changes []replacement
	for path := range strings.SplitSeq(files, "\x00") {
		if path == "" || !doublestar.MatchUnvalidated(pattern, path) {
			continue
		}
		change, changed, err := previewFile(ctx, path, program)
		if err != nil {
			return nil, err
		}
		if changed {
			changes = append(changes, change)
		}
	}
	return changes, nil
}

func previewFile(ctx context.Context, path, program string) (replacement, bool, error) {
	original, err := os.ReadFile(path)
	if err != nil {
		return replacement{}, false, err
	}
	if bytes.IndexByte(original, 0) >= 0 {
		return replacement{}, false, nil
	}
	args := []string{"-pE", program}
	if utf8.Valid(original) {
		args = append([]string{"-Mutf8", "-CSD"}, args...)
	}
	perl := exec.CommandContext(ctx, "perl", args...)
	perl.Stdin, perl.Stderr = bytes.NewReader(original), os.Stderr
	updated, err := perl.Output()
	if err != nil {
		return replacement{}, false, fmt.Errorf("my replace: %s: %w", path, err)
	}
	if bytes.Equal(original, updated) {
		return replacement{}, false, nil
	}
	if bytes.IndexByte(updated, 0) >= 0 {
		return replacement{}, false, fmt.Errorf("my replace: %s: cannot preview binary output", path)
	}
	if err := fsutil.CheckContents(path, original); err != nil {
		return replacement{}, false, err
	}
	patch := diff.Diff("a/"+path, original, "b/"+path, updated)
	if _, err := os.Stdout.Write(patch); err != nil {
		return replacement{}, false, err
	}
	return replacement{path, original, string(updated)}, true, nil
}

func applyReplacements(changes []replacement) error {
	for _, change := range changes {
		if err := fsutil.CheckContents(change.path, change.original); err != nil {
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
		if err := fsutil.ReplaceFile(change.path, change.updated, change.original, info.Mode().Perm()); err != nil {
			return fmt.Errorf("my replace: applied %d of %d files: %w", i, len(changes), err)
		}
	}
	return nil
}
