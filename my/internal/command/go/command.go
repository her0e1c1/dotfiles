package gocmd

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/filesystem"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/history"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	historycmd "github.com/her0e1c1/dotfiles/my/internal/command/history"
	"github.com/her0e1c1/dotfiles/my/internal/command/worktree"
	"github.com/spf13/cobra"
)

const fileKind = "file"

type options struct {
	here, dirty, dir bool
}

func Command(pick fzf.Picker, sh shell.Shell) *cobra.Command {
	var opts options
	cmd := &cobra.Command{
		Use:     "go [flags] [--] [directory | query]",
		Aliases: []string{"g"},
		Short:   "Enter a directory, or pick a repository, worktree, directory, file or branch in fzf",
		Long: `Enter the directory given as the only argument, or return to the previous one with -.
--here and --dirty always treat the argument as a query.

Otherwise, search recent paths and branches. The list includes the worktrees of the
current and visited repositories, even detached PR reviews. The picker omits
the current directory and branch. Ignored files do not count as changes.

Enter goes to the selection, creating a worktree for a branch if needed.
Ctrl-V toggles a preview with recent commits
and changes for worktrees. Ctrl-Y copies the path or branch name and exits.

--dir lists only visited directories, in a full-screen picker.`,
		Example: `  my go --ls --git-status ..
  my go -
  my go --ls --git-status login
  my go --dir
  my go --here
  my go --dirty
  my go --here --dirty`,
		RunE: func(cmd *cobra.Command, words []string) error {
			ctx := cmd.Context()
			if path, ok := opts.destination(sh, words); ok {
				if !sh.Enabled() && !filesystem.Directory(path) {
					return fmt.Errorf("my go: not a directory: %s", path)
				}
				return sh.ChangeDirectory(ctx, path)
			}
			if opts.dir {
				return historycmd.PickDirectory(ctx, pick, sh, words)
			}
			rows, err := opts.rows(ctx)
			if err != nil {
				return err
			}
			if opts.dirty && len(rows) == 0 {
				return errors.New("my go: no other dirty worktrees found")
			}
			return pickDestination(ctx, pick, sh, rows, words)
		},
	}
	cmd.Flags().BoolVar(&opts.here, "here", false, "Limit results to the current Git repository and its worktrees")
	cmd.Flags().BoolVar(&opts.dirty, "dirty", false, "Only show worktrees with staged, unstaged or untracked changes")
	cmd.Flags().BoolVar(&opts.dir, "dir", false, "Only show visited directories")
	cmd.MarkFlagsMutuallyExclusive("dir", "here")
	cmd.MarkFlagsMutuallyExclusive("dir", "dirty")
	return shell.WithDirectoryOutput(cmd)
}

func (opts options) destination(sh shell.Shell, words []string) (string, bool) {
	if len(words) != 1 || opts.here || opts.dirty {
		return "", false
	}
	if words[0] == "-" && !sh.Enabled() {
		return os.Getenv("OLDPWD"), true
	}
	return words[0], words[0] == "-" || filesystem.Directory(words[0])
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
	dirRows, err := pathRows(ctx, p, "dir", filesystem.WithoutCurrent(dirs), here)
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

func preview() string {
	return `label=` + fzf.ID + `
value=` + fzf.Remaining + `
case "$label" in
  '[file]') head -n 80 -- "$value" ;;
  '[dir]') ` + fzf.DirectoryListing(`"$value"`) + ` ;;
  '[branch]') ` + git.BranchLog(`"$value"`) + ` ;;
  *) ` + git.WorktreeSummary(`"$value"`) + ` ;;
esac`
}

func pickDestination(ctx context.Context, pick fzf.Picker, sh shell.Shell, rows, words []string) error {
	menu := fzf.History("go", "go", words)
	menu.Preview = fzf.Navigation(preview())
	menu.Copy = "path or branch"
	result, err := pick.Choose(ctx, rows, menu)
	if err != nil {
		return err
	}
	label, value, ok := strings.Cut(rows[result.Indices[0]], "\t")
	if !ok || value == "" {
		return fzf.ErrSelection
	}
	if result.Key == fzf.CopyKey {
		return desktop.Copy(ctx, strings.NewReader(value))
	}
	switch label {
	case "[file]":
		return history.OpenFile(ctx, sh, value, "")
	case "[branch]":
		return worktree.EnterBranch(ctx, sh, value)
	default:
		return sh.ChangeDirectory(ctx, value)
	}
}
