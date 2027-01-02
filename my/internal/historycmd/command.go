package historycmd

import (
	"context"
	"fmt"
	"io"
	"os"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

type commands struct {
	pick picker.Picker
	sh   shell.Shell
}

func AddCommands(root *cobra.Command, pick picker.Picker, sh shell.Shell) {
	c := commands{pick: pick, sh: sh}
	histories := &cobra.Command{
		Use:     "history",
		Aliases: []string{"h"},
		Short:   "Search recent commands, directories, files, repositories and branches",
		Args:    cobra.NoArgs,
		RunE:    func(cmd *cobra.Command, _ []string) error { return cmd.Help() },
	}
	histories.AddCommand(c.purgeCommand(history.VisitedDirectories, history.OpenedFiles, history.BashCommands))
	add := func(name string, build func() *cobra.Command) {
		full := build()
		full.Short += " (my " + name + ")"
		histories.AddCommand(full)

		shortcut := build()
		shortcut.Use = name + strings.TrimPrefix(shortcut.Use, shortcut.Name())
		shortcut.Hidden = true
		root.AddCommand(shortcut)
	}
	add("hc", c.commandHistory)
	add("hd", c.directoryHistory)
	add("hf", c.fileHistory)
	add("hr", c.repositoryHistory)
	add("hb", c.branchHistory)
	root.AddCommand(c.cdCommand(), c.openCommand(), c.vimCommand(), histories)
}

func (c commands) commandHistory() *cobra.Command {
	h := history.BashCommands
	var startup bool
	clean := cleanUp(h, func(path string) error {
		return history.CleanCommandFile(path, startup)
	})
	clean.Short = "Trim saved commands in HISTFILE and keep the newest copy of each, leaving #0 entries intact"
	clean.Flags().BoolVar(&startup, "startup", false, fmt.Sprintf(
		"Mark undated lines with #0 and keep them intact, "+
			"and leave the file alone unless it needs #0 marks or has %d duplicates", history.StartupDuplicateLimit))
	return c.browse(&cobra.Command{
		Use:   "command [--] [query]",
		Short: "Pick a command from the Bash history and copy it, or search and edit the history",
		Long: "Without an action, pick a command from the Bash history in fzf and copy it without running it, like copy. " +
			"List prints the history. Use -- before a query equal to an action name.",
		Example: "  my hc git\n  my hc list git\n  my hc -- clean",
	}, source{entries: listed(history.Commands), allUsage: "", open: nil},
		edit(h, c.sh), remove(h, c.pick), clean, c.purgeCommand(h), c.pickCommand())
}

func (c commands) pickCommand() *cobra.Command {
	const minCommandBytes = 5
	var stdin, insert bool
	cmd := &cobra.Command{
		Use:   "pick [--] [query]",
		Short: "Pick a command of at least five bytes in fzf and print it for editing",
		RunE: func(cmd *cobra.Command, words []string) error {
			var commands []string
			if stdin {
				data, err := io.ReadAll(os.Stdin)
				if err != nil {
					return err
				}
				commands = history.LiveCommands(string(data))
			} else {
				var err error
				commands, err = history.Commands()
				if err != nil {
					return err
				}
			}
			commands = slices.DeleteFunc(commands, func(s string) bool { return len(s) < minCommandBytes })
			if insert {
				words = []string{strings.Join(words, "")}
			}
			selected, err := c.pick.One(cmd.Context(), commands, picker.History("History", words))
			if err != nil {
				return err
			}
			if insert {
				return c.sh.SetReadline(selected, "")
			}
			_, err = fmt.Println(selected)
			return err
		},
	}
	cmd.Flags().BoolVar(&stdin, "stdin", false, "Read the output of Bash history instead of HISTFILE")
	return shell.WithReadline(c.sh, cmd, &insert)
}

func (c commands) cdCommand() *cobra.Command {
	return shell.WithDirectoryOutput(&cobra.Command{
		Use:     "cd [flags] [--] [path]",
		Short:   "Enter a directory, return with -, or pick a recent directory without a path",
		Example: "  my cd --ls --git-status ..\n  my cd -\n  my cd",
		Args:    cobra.MaximumNArgs(1),
		RunE: func(cmd *cobra.Command, args []string) error {
			if len(args) == 0 {
				return c.directorySource().pick(cmd.Context(), c.pick, nil)
			}
			path := args[0]
			if !c.sh.Enabled() {
				if path == "-" {
					path = os.Getenv("OLDPWD")
				}
				if !fsutil.Directory(path) {
					return fmt.Errorf("my cd: not a directory: %s", path)
				}
			}
			return c.sh.ChangeDirectory(cmd.Context(), path)
		},
	})
}

func (c commands) directorySource() source {
	return source{
		entries:  listed(history.Directories),
		allUsage: "",
		open: &opener{
			name:   "cd",
			short:  "Pick another visited directory in fzf and change to it",
			others: otherDirectories,
			menu: func(words []string) *picker.Menu {
				menu := picker.Paths("Directory", words)
				menu.FullScreen = true
				return menu
			},
			use: c.sh.ChangeDirectory,
		},
	}
}

func (c commands) directoryHistory() *cobra.Command {
	h := history.VisitedDirectories
	clean := cleanUp(h, func(path string) error { return history.CleanPaths(path, true) })
	return c.browse(&cobra.Command{
		Use:   "directory [--] [query]",
		Short: "Pick a visited directory and change to it, or search and edit the visits",
		Long: "Without an action, pick another visited directory in fzf and change to it, like cd. " +
			"List prints the directories. Use -- before a query equal to an action name.",
		Example: "  my hd dotfiles\n  my hd list dotfiles\n  my hd -- clean",
	}, c.directorySource(), edit(h, c.sh), remove(h, c.pick), clean, c.purgeCommand(h))
}

func (c commands) fileSource() source {
	return source{
		entries:  listed(history.Files),
		allUsage: "",
		open: &opener{
			name:   "open",
			short:  "Pick a file in fzf and open it in $EDITOR",
			others: func(files []string, _ string) []string { return files },
			menu:   func(words []string) *picker.Menu { return picker.Paths("File", words) },
			use: func(ctx context.Context, path string) error {
				return history.OpenFile(ctx, c.sh, path, "")
			},
		},
	}
}

func (c commands) fileHistory() *cobra.Command {
	h := history.OpenedFiles
	clean := cleanUp(h, func(path string) error { return history.CleanPaths(path, false) })
	return c.browse(&cobra.Command{
		Use:   "file [--] [query]",
		Short: "Pick a recent file and open it in $EDITOR, or search and edit the opened files",
		Long: "Without an action, pick a recent file in fzf and open it in $EDITOR, like open. " +
			"List prints the files. Use -- before a query equal to an action name.",
		Example: "  my hf notes\n  my hf list notes\n  my hf -- clean",
	}, c.fileSource(), edit(h, c.sh), remove(h, c.pick), clean, c.purgeCommand(h))
}
