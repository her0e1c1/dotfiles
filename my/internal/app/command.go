package app

import (
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/environment/diagnostics"
	"github.com/her0e1c1/dotfiles/my/internal/environment/historycmd"
	"github.com/her0e1c1/dotfiles/my/internal/environment/snippet"
	"github.com/her0e1c1/dotfiles/my/internal/files/links"
	"github.com/her0e1c1/dotfiles/my/internal/files/open"
	"github.com/her0e1c1/dotfiles/my/internal/files/pathcmd"
	"github.com/her0e1c1/dotfiles/my/internal/navigation/branch"
	"github.com/her0e1c1/dotfiles/my/internal/navigation/navigate"
	"github.com/her0e1c1/dotfiles/my/internal/navigation/pr"
	"github.com/her0e1c1/dotfiles/my/internal/navigation/tmux"
	"github.com/her0e1c1/dotfiles/my/internal/navigation/worktree"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/services/docker"
	"github.com/her0e1c1/dotfiles/my/internal/services/port"
	"github.com/her0e1c1/dotfiles/my/internal/services/proxy"
	"github.com/her0e1c1/dotfiles/my/internal/services/traefik"
	"github.com/her0e1c1/dotfiles/my/internal/services/watch"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
)

func Command(sh shell.Shell) *cobra.Command {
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
		desktop.CopyCommand(),
		pathcmd.Command(pick, sh),
		snippet.Command(pick, sh),
		branch.Command(pick, sh),
		docker.Command(pick, sh),
		traefik.Command(pick),
		port.Command(port.Screen{Pick: pick, Shell: sh, Routes: traefik.ActiveRoutes, All: false}),
		links.Command(pick, sh),
		proxy.Command(pick),
		navigate.Command(pick, sh),
		tmux.Command(pick),
		watch.Command(pick, sh),
		pr.Command(pick, sh),
		worktree.Command(pick, sh),
	)
	diagnostics.AddCommands(root)
	open.AddCommands(root, pick, sh)
	historycmd.AddCommands(root, pick, sh)
	showAliases(root)
	groupCommands(root)
	return root
}

func groupCommands(root *cobra.Command) {
	groups := []struct {
		group    cobra.Group
		commands []string
	}{
		{cobra.Group{ID: "navigation", Title: "Navigation:"}, []string{"cd", "go", "branch", "worktree", "tmux", "pr"}},
		{cobra.Group{ID: "files", Title: "Files:"}, []string{"open", "vim", "grep", "md", "replace", "path", "url"}},
		{cobra.Group{ID: "services", Title: "Services:"}, []string{"docker", "port", "traefik", "proxy", "watch"}},
		{
			cobra.Group{ID: "shell", Title: "Shell and environment:"},
			[]string{"history", "snippet", "copy", "info", "init", "help"},
		},
	}
	groupOf := map[string]string{}
	for _, g := range groups {
		root.AddGroup(&g.group)
		for _, name := range g.commands {
			groupOf[name] = g.group.ID
		}
	}
	for _, cmd := range root.Commands() {
		cmd.GroupID = groupOf[cmd.Name()]
	}
	root.SetHelpCommandGroupID(groupOf["help"])
}

func showAliases(root *cobra.Command) {
	for _, cmd := range root.Commands() {
		if len(cmd.Aliases) > 0 {
			cmd.Short += " (" + strings.Join(cmd.Aliases, ", ") + ")"
		}
	}
}
