package navigate

import (
	"context"
	"errors"
	"path/filepath"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/navigation/branch"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

const fileKind = "file"

type options struct {
	here, dirty bool
}

func Command(pick picker.Picker, sh shell.Shell) *cobra.Command {
	var opts options
	cmd := &cobra.Command{
		Use:     "go [flags] [--] [query]",
		Aliases: []string{"g"},
		Short:   "Pick a repository, worktree, directory, file or branch in fzf",
		Long: `Search recent paths and branches. The list includes the worktrees of the
current and visited repositories, even detached PR reviews. The picker omits
the current directory and branch. Ignored files do not count as changes.

Enter goes to the selection. Ctrl-V toggles a preview with recent commits
and changes for worktrees. Ctrl-Y copies the path or branch name and exits.`,
		Example: `  my go --ls --git-status login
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
			return pickDestination(cmd.Context(), pick, sh, rows, words)
		},
	}
	cmd.Flags().BoolVar(&opts.here, "here", false, "Limit results to the current Git repository and its worktrees")
	cmd.Flags().BoolVar(&opts.dirty, "dirty", false, "Only show worktrees with staged, unstaged or untracked changes")
	return shell.WithDirectoryOutput(cmd)
}

func (opts options) rows(ctx context.Context) ([]string, error) {
	var dirs []string
	if !opts.here || !opts.dirty {
		var err error
		dirs, err = history.Directories()
		if err != nil {
			return nil, err
		}
	}
	current := git.CheckoutAt(ctx, ".")
	visited := dirs
	if opts.here {
		if current.Root == "" {
			return nil, errors.New("my go --here: run inside a Git worktree")
		}
		visited = nil
	}
	projects, err := git.ProjectsForPaths(ctx, visited, current)
	if err != nil {
		return nil, err
	}
	if opts.dirty {
		return projectRows(ctx, &projects, true)
	}
	return historyRows(ctx, &projects, dirs, opts.here)
}

func historyRows(ctx context.Context, p *git.Projects, dirs []string, here bool) ([]string, error) {
	repoRows, err := projectRows(ctx, p, false)
	if err != nil {
		return nil, err
	}
	dirs = slices.DeleteFunc(dirs, func(dir string) bool { return p.ByPath[dir].Main != "" })
	dirRows, err := pathRows(ctx, p, "dir", fsutil.WithoutCurrent(dirs), here)
	if err != nil {
		return nil, err
	}
	files, err := history.Files()
	if err != nil {
		return nil, err
	}
	fileRows, err := pathRows(ctx, p, fileKind, files, here)
	if err != nil {
		return nil, err
	}
	branchRows, err := otherBranches(ctx, p.CurrentTrees)
	if err != nil {
		return nil, err
	}
	return slices.Concat(repoRows, dirRows, fileRows, branchRows), nil
}

func pathRows(ctx context.Context, p *git.Projects, kind string, paths []string, here bool) ([]string, error) {
	if here {
		filtered, err := git.ReadInOrder(ctx, paths, func(path string) (string, error) {
			if contains(ctx, p, path, kind) {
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

func contains(ctx context.Context, p *git.Projects, path, kind string) bool {
	dir, err := filepath.EvalSymlinks(path)
	if err != nil {
		return false
	}
	if kind == fileKind {
		dir = filepath.Dir(dir)
	}
	return p.ContainsDirectory(ctx, dir)
}

func otherBranches(ctx context.Context, trees []git.Worktree) ([]string, error) {
	if len(trees) == 0 {
		return nil, nil
	}
	branches, err := git.RecentBranches(ctx, trees)
	if err != nil {
		return nil, err
	}
	checkedOut := make(map[string]bool, len(trees))
	for _, tree := range trees {
		checkedOut[tree.Branch] = true
	}
	var rows []string
	for _, name := range branches {
		if !checkedOut[name] {
			rows = append(rows, "[branch]\t"+name)
		}
	}
	return rows, nil
}

const preview = `label=` + picker.ID + `
value=` + picker.Remaining + `
case "$label" in
  '[file]') head -n 80 -- "$value" ;;
  '[dir]') ls -A -- "$value" ;;
  '[branch]') git log -5 --oneline "refs/heads/$value" -- ;;
  *) git -C "$value" log -3 --oneline --
     git --no-optional-locks -C "$value" status --short --untracked-files=normal --ignore-submodules=none ;;
esac`

func pickDestination(ctx context.Context, pick picker.Picker, sh shell.Shell, rows, words []string) error {
	menu := picker.History("go", words)
	menu.Preview = picker.Navigation(preview)
	menu.Keys = []string{picker.CopyKey}
	menu.Header = "Enter: go   Ctrl-V: preview   Ctrl-Y: copy"
	result, err := pick.Choose(ctx, rows, menu)
	if err != nil {
		return err
	}
	label, value, ok := strings.Cut(rows[result.Indices[0]], "\t")
	if !ok || value == "" {
		return picker.ErrSelection
	}
	if result.Key == picker.CopyKey {
		return desktop.Copy(ctx, strings.NewReader(value))
	}
	switch label {
	case "[file]":
		return history.OpenFile(ctx, sh, value, "")
	case "[branch]":
		return branch.Switch(ctx, sh, value)
	default:
		return sh.ChangeDirectory(ctx, value)
	}
}
