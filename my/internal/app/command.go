package app

import (
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/branch"
	"github.com/her0e1c1/dotfiles/my/internal/diagnostics"
	"github.com/her0e1c1/dotfiles/my/internal/docker"
	"github.com/her0e1c1/dotfiles/my/internal/files"
	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/links"
	"github.com/her0e1c1/dotfiles/my/internal/navigate"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/port"
	"github.com/her0e1c1/dotfiles/my/internal/proxy"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/her0e1c1/dotfiles/my/internal/snippet"
	"github.com/her0e1c1/dotfiles/my/internal/tmux"
	"github.com/her0e1c1/dotfiles/my/internal/traefik"
	"github.com/her0e1c1/dotfiles/my/internal/watch"
	"github.com/her0e1c1/dotfiles/my/internal/worktree"
	"github.com/spf13/cobra"
)

func Command() *cobra.Command {
	root := &cobra.Command{
		Use:   "my",
		Short: "Find what you are working on, then enter, show or clean it up",
		PersistentPreRunE: func(cmd *cobra.Command, _ []string) error {
			if err := cmd.ValidateFlagGroups(); err != nil {
				return err
			}
			cmd.SilenceErrors, cmd.SilenceUsage = true, true
			return nil
		},
		CompletionOptions: cobra.CompletionOptions{DisableDefaultCmd: true},
	}
	root.Long = root.Short + `.

Actions that remove things mean the same in every command group:
  rm     Remove the entries you choose` + picker.MultiSelectHelp + `
  clean  Remove only what a rule finds no longer needed, keeping unsaved and unmerged work
  purge  Remove what a rule finds, including unsaved or unmerged work`
	pick := picker.New()
	root.AddCommand(
		initCommand(),
		shell.CopyCommand(),
		shell.PathCommand(pick),
		snippet.Command(pick),
		branch.Command(pick),
		docker.Command(pick),
		traefik.Command(pick),
		port.Command(pick),
		links.Command(pick),
		proxy.Command(pick),
		navigate.Command(pick),
		tmux.Command(pick),
		watch.Command(pick),
		worktree.Command(pick),
	)
	diagnostics.AddCommands(root)
	files.AddCommands(root, pick)
	history.AddCommands(root, pick)
	showAliases(root)
	return root
}

func showAliases(root *cobra.Command) {
	for _, cmd := range root.Commands() {
		if len(cmd.Aliases) > 0 {
			cmd.Short += " (" + strings.Join(cmd.Aliases, ", ") + ")"
		}
	}
}
