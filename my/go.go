package main

import (
	"context"
	"errors"
	"path/filepath"
	"slices"
	"strings"

	"github.com/spf13/cobra"
)

const (
	repoKind   = "repo"
	fileKind   = "file"
	branchKind = "branch"
	copyKey    = "ctrl-y"
)

type goOptions struct {
	here, dirty bool
}

func goCommand() *cobra.Command {
	var opts goOptions
	cmd := &cobra.Command{
		Use:     "go [flags] [--] [query]",
		Aliases: []string{"g"},
		Short:   "Pick a repository, worktree, directory, file or branch in fzf",
		Long: `Search recent paths and branches. The repo kind in go_kinds includes the
worktrees of the current and visited repositories, even detached PR reviews.
The picker omits the current directory and branch. Ignored files do not
count as changes. Use --dirty to search all worktrees even if go_kinds
omits repo.

Enter goes to the selection. Ctrl-P toggles a preview with recent commits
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
	cfg, err := loadSettings()
	if err != nil {
		return nil, err
	}
	var dirs []string
	if !opts.here || !opts.dirty {
		dirs, err = existingPaths(cfg.DirectoryHistory, true)
		if err != nil {
			return nil, err
		}
	}
	var projects goProjects
	if opts.here || opts.dirty || slices.Contains(cfg.GoKinds, repoKind) {
		projects, err = navigationProjects(ctx, dirs, opts.here)
		if err != nil {
			return nil, err
		}
	}
	if opts.dirty {
		return projects.rows(ctx, true)
	}
	return projects.history(ctx, cfg.GoKinds, dirs, cfg.FileHistory, opts.here)
}

func (p *goProjects) history(ctx context.Context, kinds, dirs []string, filePath string, here bool) ([]string, error) {
	checkedOut := p.checkedOut
	if slices.Contains(kinds, repoKind) {
		dirs = slices.DeleteFunc(dirs, func(dir string) bool { return p.byPath[dir].main != "" })
	} else {
		checkedOut = nil
	}
	var rows []string
	for _, kind := range kinds {
		var entries []string
		var err error
		switch kind {
		case repoKind:
			entries, err = p.rows(ctx, false)
		case "dir":
			entries, err = p.pathRows(ctx, kind, withoutCurrent(dirs), here)
		case fileKind:
			files, fileErr := existingPaths(filePath, false)
			if fileErr != nil {
				return nil, fileErr
			}
			entries, err = p.pathRows(ctx, kind, files, here)
		case branchKind:
			entries, err = otherBranches(ctx, checkedOut)
		}
		if err != nil {
			return nil, err
		}
		rows = append(rows, entries...)
	}
	return rows, nil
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
			root, gitErr := quietOutput(ctx, "git", "-C", dir, "rev-parse", "--show-toplevel")
			return gitErr == nil && p.byPath[root].main != ""
		}
	}
	return false
}

func otherBranches(ctx context.Context, checkedOut map[string]bool) ([]string, error) {
	var rows []string
	if root, err := quietOutput(ctx, "git", "rev-parse", "--show-toplevel"); err == nil {
		current, branches, readErr := recentBranches(ctx, root, true)
		if readErr != nil {
			return nil, readErr
		}
		for _, name := range branches {
			if name != current && !checkedOut[name] {
				rows = append(rows, "[branch]\t"+name)
			}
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
		"--header", "Enter: "+action+"   Ctrl-P: preview   Ctrl-Y: copy", "--with-shell", "sh -c",
		"--preview", goPreview, "--preview-window", "down,40%,hidden,wrap",
		"--bind", "ctrl-p:toggle-preview", "--expect", copyKey)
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
