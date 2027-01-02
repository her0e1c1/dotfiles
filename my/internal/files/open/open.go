package open

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"slices"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

type opener struct {
	suffixes []string
	record   bool
	open     func(ctx context.Context, path string) error
}

const maxOpenArgs = 2

const openHelp = `Open a directory in $EDITOR. Use my open -- list for a path named list.
Open an existing file in a way chosen by its extension, ignoring case:

  .md .markdown          glow
  .csv .tsv              csvlens
  .html .htm             the browser, like --browser
  images and .pdf        the default application
  .tar, .tar.* and .t*z  tar, into the current directory
  .zip .lzh .arj         unzip, lha or unarj, into the current directory
  .gz .bz2 .Z            gzip, bzip2 or uncompress, beside the file
  anything else          $EDITOR

Without a path, pick a file or directory in fzf. my open list prints the same candidates.
Recent files come first, then files listed by ripgrep and their parent directories.
The search skips hidden and ignored entries.
A line number opens the file in $EDITOR at that line.
Files opened in $EDITOR, glow, csvlens or the browser are recorded in the file history.

--edit opens any file in $EDITOR. A missing file is created first.
With more than one argument, a directory, or an argument that starts with - or +,
--edit passes the arguments to $EDITOR unchanged.

--browser serves a file or directory on a free loopback port and opens it in the browser until Ctrl-C.
Without a path, it picks an HTML or OpenAPI file in fzf. A single match opens directly.
YAML and JSON files open in Swagger UI, which loads from a CDN and needs network access.
Other files and directories are served as they are.
A directory serves itself and a file serves the directory that contains it.
An OpenAPI file below the current directory serves the current directory, so $ref can reach parent directories.

While a page is served, any local process can read the whole served directory, including hidden files such as .env.`

func openCommand(pick picker.Picker, sh shell.Shell) *cobra.Command {
	var edit, browser bool
	cmd := &cobra.Command{
		Use:     "open [flags] [--] [path [line]]",
		Aliases: []string{"o"},
		Short:   "Open a file or directory, extract an archive or serve a path in the browser",
		Long:    openHelp,
		Example: "  my open\n  my open notes.md\n  my open --edit data.csv\n  my open --edit new-notes.txt\n" +
			"  my open --edit -- -R first.go second.go\n  my open backup.tar.gz\n  my open main.go 12\n" +
			"  my open --browser openapi.yaml\n  my open --browser",
		Args: func(cmd *cobra.Command, args []string) error {
			switch {
			case edit:
				return nil
			case !browser:
				return cobra.MaximumNArgs(maxOpenArgs)(cmd, args)
			case len(args) > 1:
				return errors.New("my open: --browser takes no line number")
			default:
				return nil
			}
		},
		RunE: func(cmd *cobra.Command, args []string) error {
			ctx := cmd.Context()
			if browser {
				return serveInBrowser(ctx, pick, args)
			}
			if len(args) == 0 {
				selected, err := pickPaths(ctx, pick, picker.Paths("Path", "open", nil))
				if err != nil {
					return err
				}
				if history.EditorOption(selected) {
					selected = explicitPath(selected)
				}
				args = []string{selected}
			}
			if edit {
				return editFiles(ctx, sh, args)
			}
			return openFile(ctx, sh, args)
		},
	}
	cmd.Flags().BoolVar(&edit, "edit", false,
		"Open the file in $EDITOR whatever its extension, creating it if missing, or pass the arguments to $EDITOR")
	cmd.Flags().BoolVarP(&browser, "browser", "b", false,
		"Serve the file or directory in the browser, or pick an HTML or OpenAPI file without a path")
	cmd.MarkFlagsMutuallyExclusive("edit", "browser")
	cmd.AddCommand(listCommand(pick, sh))
	return cmd
}

func editFiles(ctx context.Context, sh shell.Shell, args []string) error {
	if len(args) > 1 || history.EditorOption(args[0]) || fsutil.Directory(args[0]) {
		return sh.Edit(ctx, args...)
	}
	if !fsutil.RegularFile(args[0]) {
		if err := process.Run(ctx, "touch", "--", args[0]); err != nil {
			return err
		}
	}
	return history.OpenFile(ctx, sh, args[0], "")
}

func openFile(ctx context.Context, sh shell.Shell, args []string) error {
	path, line := args[0], ""
	if len(args) == maxOpenArgs {
		if n, err := strconv.ParseUint(args[1], 10, 64); err != nil || n == 0 {
			return errors.New("my open: line must be a positive integer")
		}
		line = args[1]
	}
	if fsutil.Directory(path) {
		if line != "" {
			return errors.New("my open: a line number requires a file")
		}
		return sh.Edit(ctx, history.EditorFileArgs(path, "")...)
	}
	if handler, ok := openerFor(path); ok && line == "" {
		if !fsutil.RegularFile(path) {
			return fmt.Errorf("%s doesn't exist", path)
		}
		if handler.record {
			history.Record(path)
		}
		return handler.open(ctx, path)
	}
	return history.OpenFile(ctx, sh, path, line)
}

func openerFor(path string) (opener, bool) {
	name := strings.ToLower(path)
	all := openers()
	i := slices.IndexFunc(all, func(o opener) bool {
		return slices.ContainsFunc(o.suffixes, func(suffix string) bool { return strings.HasSuffix(name, suffix) })
	})
	if i < 0 {
		return opener{suffixes: nil, record: false, open: nil}, false
	}
	return all[i], true
}

func openers() []opener {
	view := func(suffixes []string, open func(context.Context, string) error) opener {
		return opener{suffixes: suffixes, record: true, open: open}
	}
	external := func(suffixes []string, name string, args ...string) opener {
		return opener{suffixes: suffixes, record: false, open: func(ctx context.Context, path string) error {
			return process.Run(ctx, name, append(slices.Clone(args), explicitPath(path))...)
		}}
	}
	return []opener{
		view([]string{".md", ".markdown"}, glow),
		view([]string{".csv"}, func(ctx context.Context, path string) error {
			return process.Run(ctx, "csvlens", "--", path)
		}),
		view([]string{".tsv"}, func(ctx context.Context, path string) error {
			return process.Run(ctx, "csvlens", "--tab-separated", "--", path)
		}),
		view([]string{".html", ".htm"}, func(ctx context.Context, path string) error {
			target, err := resolveView(path)
			if err != nil {
				return err
			}
			return target.serve(ctx)
		}),
		{
			suffixes: []string{".png", ".jpg", ".jpeg", ".gif", ".webp", ".bmp", ".heic", ".pdf"},
			record:   false,
			open: func(ctx context.Context, path string) error {
				return desktop.OpenURL(ctx, explicitPath(path))
			},
		},
		external([]string{
			".tar", ".tar.gz", ".tgz", ".tar.xz", ".txz", ".tar.bz2", ".tbz", ".tbz2", ".tar.z",
		}, "tar", "xvf"),
		external([]string{".zip"}, "unzip"),
		external([]string{".lzh"}, "lha", "e"),
		external([]string{".arj"}, "unarj", "x"),
		external([]string{".gz"}, "gzip", "-dk"),
		external([]string{".bz2"}, "bzip2", "-dk"),
		external([]string{".z"}, "uncompress"),
	}
}

func explicitPath(path string) string {
	if filepath.IsAbs(path) {
		return path
	}
	return "./" + path
}

func glow(ctx context.Context, file string) error {
	width, err := process.Output(ctx, "tput", "cols")
	if err != nil {
		return err
	}
	return process.Run(ctx, "glow", "--tui", "--width", width, "--", file)
}
