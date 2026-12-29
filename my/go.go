package main

import (
	"context"
	"errors"
	"path/filepath"
	"slices"
	"strings"

	"github.com/spf13/cobra"
)

const fileKind = "file"

type goOptions struct {
	here, dirty bool
}

func goCommand() *cobra.Command {
	var opts goOptions
	cmd := &cobra.Command{
		Use:     "go [flags] [--] [query]",
		Aliases: []string{"g"},
		Short:   "Pick a repository, worktree, directory, file or branch in fzf",
		Long: `Search recent paths and branches. The list includes the worktrees of the
current and visited repositories, even detached PR reviews. The picker omits
the current directory and branch. Ignored files do not count as changes.

Enter goes to the selection. Ctrl-V toggles a preview with recent commits
and changes for worktrees. Ctrl-Y copies the path or branch name and exits.`,
		Example: `  my go login
  my g --here
  my go --dirty
  my go --here --dirty`,
		RunE: func(cmd *cobra.Command, words []string) error {
			rows, err := opts.rows(cmd.Context())
			if err != nil {
				return err
			}
			if opts.dirty && len(rows) == 0 {
				return errors.New("my go: no other dirty worktrees found")
			}
			return pickDestination(cmd.Context(), rows, words)
		},
	}
	cmd.Flags().BoolVar(&opts.here, "here", false, "Limit results to the current Git repository and its worktrees")
	cmd.Flags().BoolVar(&opts.dirty, "dirty", false, "Only show worktrees with staged, unstaged or untracked changes")
	return cmd
}

func (opts goOptions) rows(ctx context.Context) ([]string, error) {
	var dirs []string
	if !opts.here || !opts.dirty {
		var err error
		dirs, err = existingPaths(directoryHistoryPath(), true)
		if err != nil {
			return nil, err
		}
	}
	current := checkoutAt(ctx, ".")
	visited := dirs
	if opts.here {
		if current.root == "" {
			return nil, errors.New("my go --here: run inside a Git worktree")
		}
		visited = nil
	}
	projects, err := projectsForPaths(ctx, visited, current)
	if err != nil {
		return nil, err
	}
	if opts.dirty {
		return projects.rows(ctx, true)
	}
	return projects.history(ctx, dirs, opts.here)
}

func (p *goProjects) history(ctx context.Context, dirs []string, here bool) ([]string, error) {
	repoRows, err := p.rows(ctx, false)
	if err != nil {
		return nil, err
	}
	dirs = slices.DeleteFunc(dirs, func(dir string) bool { return p.byPath[dir].main != "" })
	dirRows, err := p.pathRows(ctx, "dir", withoutCurrent(dirs), here)
	if err != nil {
		return nil, err
	}
	files, err := existingPaths(fileHistoryPath(), false)
	if err != nil {
		return nil, err
	}
	fileRows, err := p.pathRows(ctx, fileKind, files, here)
	if err != nil {
		return nil, err
	}
	branchRows, err := otherBranches(ctx, p.currentTrees)
	if err != nil {
		return nil, err
	}
	return slices.Concat(repoRows, dirRows, fileRows, branchRows), nil
}

func (p *goProjects) pathRows(ctx context.Context, kind string, paths []string, here bool) ([]string, error) {
	if here {
		filtered, err := readGitInOrder(ctx, paths, func(path string) (string, error) {
			if p.contains(ctx, path, kind) {
				return path, nil
			}
			return "", nil
		})
		if err != nil {
			return nil, err
		}
		paths = filtered
	}
	var rows []string
	for _, path := range paths {
		if path != "" {
			rows = append(rows, "["+kind+"]\t"+path)
		}
	}
	return rows, nil
}

func (p *goProjects) contains(ctx context.Context, path, kind string) bool {
	dir, err := filepath.EvalSymlinks(path)
	if err != nil {
		return false
	}
	if kind == fileKind {
		dir = filepath.Dir(dir)
	}
	for parent := dir; parent != filepath.Dir(parent); parent = filepath.Dir(parent) {
		if p.byPath[parent].main != "" {
			root, gitErr := gitPaths(ctx, dir, "--show-toplevel")
			return gitErr == nil && p.byPath[root].main != ""
		}
	}
	return false
}

func otherBranches(ctx context.Context, trees []worktree) ([]string, error) {
	if len(trees) == 0 {
		return nil, nil
	}
	branches, err := recentBranches(ctx, trees)
	if err != nil {
		return nil, err
	}
	checkedOut := make(map[string]bool, len(trees))
	for _, tree := range trees {
		checkedOut[tree.branch] = true
	}
	var rows []string
	for _, name := range branches {
		if !checkedOut[name] {
			rows = append(rows, "[branch]\t"+name)
		}
	}
	return rows, nil
}

const goPreview = `label={1}
value={s2..}
case "$label" in
  '[file]') head -n 80 -- "$value" ;;
  '[dir]') ls -A -- "$value" ;;
  '[branch]') git log -5 --oneline "refs/heads/$value" -- ;;
  *) git -C "$value" log -3 --oneline --
     git --no-optional-locks -C "$value" status --short --untracked-files=normal --ignore-submodules=none ;;
esac`

func chooseDestination(ctx context.Context, rows, words []string, action string) (string, string, error) {
	if len(rows) == 0 {
		return "", "", errNoHistory
	}
	result, err := fzfOutput(ctx, rows, "\x00", "--scheme=history", "--read0", "--print0", "--no-multi",
		"--prompt", action+" > ", "--query", strings.Join(words, " "), "--delimiter", `\t`,
		"--header", "Enter: "+action+"   Ctrl-V: preview   Ctrl-Y: copy", "--with-shell", "sh -c",
		"--preview", goPreview, "--preview-window", "down,40%,hidden,wrap",
		"--bind", previewBinding, "--expect", copyKey)
	if err != nil {
		return "", "", err
	}
	return destination(rows, result)
}

func pickDestination(ctx context.Context, rows, words []string) error {
	label, value, err := chooseDestination(ctx, rows, words, "go")
	if err != nil {
		return err
	}
	switch label {
	case copyKey:
		return copyToClipboard(ctx, strings.NewReader(value))
	case "[file]":
		return openFile(ctx, value, "")
	case "[branch]":
		return switchBranch(ctx, value)
	default:
		return changeDirectory(value, true)
	}
}

func destination(rows, result []string) (string, string, error) {
	const keyAndRow = 2
	if len(result) != keyAndRow || !slices.Contains(rows, result[1]) {
		return "", "", errSelection
	}
	label, value, ok := strings.Cut(result[1], "\t")
	if !ok || value == "" {
		return "", "", errSelection
	}
	switch result[0] {
	case copyKey:
		return copyKey, value, nil
	case "":
		return label, value, nil
	default:
		return "", "", errSelection
	}
}
