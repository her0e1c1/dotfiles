package historycmd

import (
	"fmt"
	"slices"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/history"
	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"github.com/spf13/cobra"
)

func (c commands) purgeCommand(targets ...target) *cobra.Command {
	scope := "command, directory and file histories"
	if len(targets) == 1 {
		scope = targets[0].name + " history"
	}
	short := "Clear the " + scope + " after confirmation"
	long := short + ".\nShow saved entry counts and paths without printing the entries."
	if slices.ContainsFunc(targets, func(t target) bool { return t.clearsShell }) {
		long += `
Clear HISTFILE and, with my init bash, the calling shell's history.
Other shells keep their in-memory history.`
	}
	if slices.ContainsFunc(targets, func(t target) bool { return t.feedsRepositories }) {
		long += `
This also clears the visits used by my history repository. The prompt hook records
the current directory again at the next prompt.`
	}
	if slices.ContainsFunc(targets, func(t target) bool { return t.keep }) {
		long += "\nKeep the files, directories and Git reflogs intact."
	}
	return &cobra.Command{
		Use:   cli.PurgeAction,
		Short: short,
		Long:  long,
		Args:  cobra.NoArgs,
		RunE: func(*cobra.Command, []string) error {
			return c.purgeHistories(targets)
		},
	}
}

func purgeTargets(targets []target) ([]history.Clearing, string, error) {
	var clearings []history.Clearing
	var preview []byte
	for _, t := range targets {
		clearing, err := t.Clear()
		if err != nil {
			return nil, "", err
		}
		if clearing.Count == 0 {
			continue
		}
		preview = fmt.Appendf(preview, "%s  %d %s  %q\n",
			t.name, clearing.Count, history.EntryNoun(clearing.Count), clearing.Path)
		clearings = append(clearings, clearing)
	}
	return clearings, string(preview), nil
}

func (c commands) purgeHistories(targets []target) error {
	clearings, preview, err := purgeTargets(targets)
	if err != nil {
		return err
	}
	clearShell := c.sh.Enabled() && slices.ContainsFunc(targets, func(t target) bool { return t.clearsShell })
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
	for _, clearing := range clearings {
		if err := clearing.Apply(); err != nil {
			return err
		}
	}
	if clearShell {
		return c.sh.ClearHistory()
	}
	return nil
}
