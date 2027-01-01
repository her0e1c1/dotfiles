package history

import (
	"context"
	"fmt"
	"io"
	"os"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

type historyPicker interface {
	One(ctx context.Context, rows []string, menu *picker.Menu) (string, error)
	Many(ctx context.Context, rows []string, menu *picker.Menu) ([]string, error)
}

type commands struct{ pick historyPicker }

func AddCommands(root *cobra.Command, pick historyPicker) {
	c := commands{pick: pick}
	histories := &cobra.Command{
		Use:     "history",
		Aliases: []string{"h"},
		Short:   "Search recent commands, directories, files, repositories and branches",
		Args:    cobra.NoArgs,
		RunE:    func(cmd *cobra.Command, _ []string) error { return cmd.Help() },
	}
	histories.AddCommand(purgeCommand(visitedDirectories, openedFiles, bashCommands))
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
	root.AddCommand(c.cdCommand(), openCommand(), c.vimCommand(), histories)
}

func (c commands) commandHistory() *cobra.Command {
	h := bashCommands
	var startup bool
	clean := h.cleanUp(func(path string) error {
		return cleanCommandFile(path, startup)
	})
	clean.Short = "Trim saved commands in HISTFILE and keep the newest copy of each, leaving #0 entries intact"
	clean.Flags().BoolVar(&startup, "startup", false, fmt.Sprintf(
		"Mark undated lines with #0 and keep them intact, "+
			"and leave the file alone unless it needs #0 marks or has %d duplicates", startupDuplicateLimit))
	return cli.WithDefault(&cobra.Command{
		Use:   "command [--] [query]",
		Short: "Pick a command from the Bash history and copy it, or search and edit the history",
		Long: "Without an action, pick a command from the Bash history in fzf and copy it without running it, like copy. " +
			"List prints the history. Use -- before a query equal to an action name.",
		Example: "  my hc git\n  my hc list git\n  my hc -- clean",
	}, h.copy(c.pick), h.list(), h.edit(), h.remove(c.pick), clean, purgeCommand(h), c.pickCommand())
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
				commands = liveCommands(string(data))
			} else {
				var err error
				commands, err = Commands()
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
				return shell.SetReadline(selected, "")
			}
			_, err = fmt.Println(selected)
			return err
		},
	}
	cmd.Flags().BoolVar(&stdin, "stdin", false, "Read the output of Bash history instead of HISTFILE")
	return shell.WithReadline(cmd, &insert)
}

func (c commands) cdCommand() *cobra.Command {
	return shell.WithDirectoryOutput(&cobra.Command{
		Use:     "cd [flags] [--] [path]",
		Short:   "Enter a directory, return with -, or pick a recent directory without a path",
		Example: "  my cd --ls --git-status ..\n  my cd -\n  my cd",
		Args:    cobra.MaximumNArgs(1),
		RunE: func(cmd *cobra.Command, args []string) error {
			if len(args) == 0 {
				return c.pickDirectory(cmd, nil)
			}
			path := args[0]
			if !shell.Enabled() {
				if path == "-" {
					path = os.Getenv("OLDPWD")
				}
				if !fsutil.Directory(path) {
					return fmt.Errorf("my cd: not a directory: %s", path)
				}
			}
			return shell.ChangeDirectory(cmd.Context(), path)
		},
	})
}

func (c commands) pickDirectory(cmd *cobra.Command, words []string) error {
	directories, err := Directories()
	if err != nil {
		return err
	}
	others := fsutil.WithoutCurrent(directories)
	menu := picker.Paths("Directory", words)
	menu.FullScreen = true
	selected, err := c.pick.One(cmd.Context(), others, menu)
	if err != nil {
		return err
	}
	return shell.ChangeDirectory(cmd.Context(), selected)
}

func (c commands) directoryHistory() *cobra.Command {
	h := visitedDirectories
	clean := h.cleanUp(func(path string) error { return cleanPaths(path, true) })
	list := h.list()
	visits := list.RunE
	repo := list.Flags().Bool("repo", false, "List Git repositories, excluding linked worktrees")
	list.RunE = func(cmd *cobra.Command, terms []string) error {
		if *repo {
			return listRepositories(cmd, terms)
		}
		return visits(cmd, terms)
	}
	cmd := cli.WithDefault(&cobra.Command{
		Use:   "directory [--] [query]",
		Short: "Pick a visited directory and change to it, or search and edit the visits",
		Long: "Without an action, pick another visited directory in fzf and change to it, like cd. " +
			"List prints the directories. Use -- before a query equal to an action name.",
		Example: "  my hd dotfiles\n  my hd list dotfiles\n  my hd -- clean",
	}, &cobra.Command{
		Use:   "cd [--] [query]",
		Short: "Pick another visited directory in fzf and change to it",
		RunE:  c.pickDirectory,
	}, list, h.edit(), h.copy(c.pick), h.remove(c.pick), clean, purgeCommand(h))
	return shell.WithDirectoryOutput(cmd, "cd")
}

func (c commands) fileHistory() *cobra.Command {
	h := openedFiles
	clean := h.cleanUp(func(path string) error { return cleanPaths(path, false) })
	return cli.WithDefault(&cobra.Command{
		Use:   "file [--] [query]",
		Short: "Pick a recent file and open it in $EDITOR, or search and edit the opened files",
		Long: "Without an action, pick a recent file in fzf and open it in $EDITOR, like open. " +
			"List prints the files. Use -- before a query equal to an action name.",
		Example: "  my hf notes\n  my hf list notes\n  my hf -- clean",
	}, &cobra.Command{
		Use:   "open [--] [query]",
		Short: "Pick a file in fzf and open it in $EDITOR",
		RunE: func(cmd *cobra.Command, words []string) error {
			return c.openRecentFile(cmd.Context(), words)
		},
	}, h.list(), h.edit(), h.copy(c.pick), h.remove(c.pick), clean, purgeCommand(h))
}
