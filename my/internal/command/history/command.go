package historycmd

import (
	"context"
	"fmt"
	"io"
	"os"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/history"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"github.com/spf13/cobra"
)

type commands struct {
	pick fzf.Picker
	sh   shell.Shell
}

func AddCommands(root *cobra.Command, pick fzf.Picker, sh shell.Shell) {
	c := commands{pick: pick, sh: sh}
	histories := &cobra.Command{
		Use:     "history",
		Aliases: []string{"h"},
		Short:   "Search recent commands, directories, files, repositories and branches",
		Args:    cobra.NoArgs,
		RunE:    func(cmd *cobra.Command, _ []string) error { return cmd.Help() },
	}
	histories.AddCommand(c.purgeCommand(directoryTarget(), fileTarget(), commandTarget()))
	var shortcuts []string
	add := func(name string, build func() *cobra.Command) {
		cmd := build()
		label := cmd.Name() + " (" + name + ")"
		cmd.Annotations = map[string]string{"helpName": label}
		shortcuts = append(shortcuts, histories.Name()+" "+label)
		histories.AddCommand(cmd)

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
	root.AddCommand(histories)
	root.Long += "\n\nHistory shortcuts:\n  " + strings.Join(shortcuts, "\n  ")
}

func (c commands) commandHistory() *cobra.Command {
	t := commandTarget()
	var startup bool
	clean := t.cleanUp()
	clean.RunE = func(*cobra.Command, []string) error {
		if startup {
			return history.BashHistory{}.CleanStartup()
		}
		return history.BashHistory{}.Clean()
	}
	clean.Short = "Trim saved commands in HISTFILE and keep the newest copy of each, leaving #0 entries intact"
	clean.Flags().BoolVar(&startup, "startup", false, fmt.Sprintf(
		"Mark undated lines with #0 and keep them intact, "+
			"and leave the file alone unless it needs #0 marks or has %d duplicates", history.StartupDuplicateLimit))
	return c.browse(&cobra.Command{
		Use:   "command [--] [query]",
		Short: "Pick a command from the Bash history and copy it, or search and edit the history",
		Long: "Without an action, pick a command from the Bash history in fzf and copy it without running it, like copy. " +
			"List prints the history. Use -- before a query equal to an action name.",
		Example: "  my history command git\n  my history command list git\n  my history command -- clean",
	}, source{entries: listed(history.Commands), allUsage: "", open: nil},
		t.edit(c.sh), t.remove(c.pick), clean, c.purgeCommand(t), c.pickCommand())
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
			selected, err := c.pick.One(cmd.Context(), commands, fzf.History("History", "choose", words))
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

func PickDirectory(ctx context.Context, pick fzf.Picker, sh shell.Shell, words []string) error {
	return commands{pick: pick, sh: sh}.directorySource().pick(ctx, pick, words)
}

func (c commands) directorySource() source {
	return source{
		entries:  listed(history.Directories),
		allUsage: "",
		open: &opener{
			name:   "go",
			short:  "Pick another visited directory in fzf and change to it",
			others: otherDirectories,
			menu: func(words []string) *fzf.Menu {
				menu := fzf.Paths("Directory", "go", words)
				menu.Preview, menu.Copy = fzf.Navigation(fzf.DirectoryListing(fzf.ID)), "path"
				menu.FullScreen = true
				return menu
			},
			use: c.sh.ChangeDirectory,
		},
	}
}

func (c commands) directoryHistory() *cobra.Command {
	t := directoryTarget()
	return c.browse(&cobra.Command{
		Use:   "directory [--] [query]",
		Short: "Pick a visited directory and change to it, or search and edit the visits",
		Long: "Without an action, pick another visited directory in fzf and change to it, like go. " +
			"List prints the directories. Use -- before a query equal to an action name.",
		Example: "  my history directory dotfiles\n  my history directory list dotfiles\n  my history directory -- clean",
	}, c.directorySource(), t.edit(c.sh), t.remove(c.pick), t.cleanUp(), c.purgeCommand(t))
}

func (c commands) fileSource() source {
	return source{
		entries:  listed(history.Files),
		allUsage: "",
		open: &opener{
			name:   "open",
			short:  "Pick a file in fzf and open it in $EDITOR",
			others: func(files []string, _ string) []string { return files },
			menu:   func(words []string) *fzf.Menu { return fzf.Paths("File", "open", words) },
			use: func(ctx context.Context, path string) error {
				return history.OpenFile(ctx, c.sh, path, "")
			},
		},
	}
}

func (c commands) fileHistory() *cobra.Command {
	t := fileTarget()
	return c.browse(&cobra.Command{
		Use:   "file [--] [query]",
		Short: "Pick a recent file and open it in $EDITOR, or search and edit the opened files",
		Long: "Without an action, pick a recent file in fzf and open it in $EDITOR, like open. " +
			"List prints the files. Use -- before a query equal to an action name.",
		Example: "  my history file notes\n  my history file list notes\n  my history file -- clean",
	}, c.fileSource(), t.edit(c.sh), t.remove(c.pick), t.cleanUp(), c.purgeCommand(t))
}
