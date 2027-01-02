package historycmd

import (
	"fmt"
	"slices"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

func (c commands) purgeCommand(kinds ...history.Kind) *cobra.Command {
	scope := "command, directory and file histories"
	if len(kinds) == 1 {
		scope = string(kinds[0]) + " history"
	}
	short := "Clear the " + scope + " after confirmation"
	long := short + ".\nShow saved entry counts and paths without printing the entries."
	if slices.Contains(kinds, history.BashCommands) {
		long += `
Clear HISTFILE and, with my init bash, the calling shell's history.
Other shells keep their in-memory history.`
	}
	if slices.Contains(kinds, history.VisitedDirectories) {
		long += `
This also clears the visits used by my hr. The prompt hook records
the current directory again at the next prompt.`
	}
	if slices.Contains(kinds, history.VisitedDirectories) || slices.Contains(kinds, history.OpenedFiles) {
		long += "\nKeep the files, directories and Git reflogs intact."
	}
	return &cobra.Command{
		Use:   cli.PurgeAction,
		Short: short,
		Long:  long,
		Args:  cobra.NoArgs,
		RunE: func(*cobra.Command, []string) error {
			return c.purgeHistories(kinds)
		},
	}
}

func (c commands) purgeHistories(kinds []history.Kind) error {
	files, preview, err := history.PurgeTargets(kinds)
	if err != nil {
		return err
	}
	clearShell := c.sh.Enabled() && slices.Contains(kinds, history.BashCommands)
	if clearShell {
		preview += "This will also clear the calling Bash shell's history.\n"
	}
	if preview == "" {
		_, err = fmt.Println("No history to purge.")
		return err
	}
	ok, err := process.Confirm(preview + "Clear this history? [y/N] ")
	if err != nil || !ok {
		return err
	}
	for _, file := range files {
		if err := file.Clear(); err != nil {
			return err
		}
	}
	if clearShell {
		return c.sh.ClearHistory()
	}
	return nil
}
