package app

import (
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	copycmd "github.com/her0e1c1/dotfiles/my/internal/command/copy"
	"github.com/her0e1c1/dotfiles/my/internal/command/docker"
	gocmd "github.com/her0e1c1/dotfiles/my/internal/command/go"
	"github.com/her0e1c1/dotfiles/my/internal/command/grep"
	historycmd "github.com/her0e1c1/dotfiles/my/internal/command/history"
	"github.com/her0e1c1/dotfiles/my/internal/command/info"
	initcmd "github.com/her0e1c1/dotfiles/my/internal/command/init"
	"github.com/her0e1c1/dotfiles/my/internal/command/open"
	"github.com/her0e1c1/dotfiles/my/internal/command/port"
	"github.com/her0e1c1/dotfiles/my/internal/command/pr"
	"github.com/her0e1c1/dotfiles/my/internal/command/proxy"
	"github.com/her0e1c1/dotfiles/my/internal/command/replace"
	"github.com/her0e1c1/dotfiles/my/internal/command/snippet"
	"github.com/her0e1c1/dotfiles/my/internal/command/tmux"
	"github.com/her0e1c1/dotfiles/my/internal/command/traefik"
	urlcmd "github.com/her0e1c1/dotfiles/my/internal/command/url"
	"github.com/her0e1c1/dotfiles/my/internal/command/watch"
	"github.com/her0e1c1/dotfiles/my/internal/command/worktree"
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
  rm     Remove the entries you choose` + fzf.MultiSelectHelp + `
  clean  Remove only what a rule finds no longer needed, keeping unsaved and unmerged work
  purge  Remove what a rule finds, including unsaved or unmerged work`
	pick := fzf.New()
	screen := port.Screen{Pick: pick, Shell: sh, Routes: traefik.ActiveRoutes, All: false}
	root.AddCommand(
		copycmd.Command(),
		docker.Command(pick, sh),
		gocmd.Command(pick, sh),
		grep.Command(pick, sh),
		info.Command(),
		initcmd.Command(),
		open.Command(pick, sh),
		port.Command(screen),
		pr.Command(pick, sh),
		proxy.Command(pick),
		replace.Command(),
		snippet.Command(pick, sh),
		tmux.Command(pick),
		traefik.Command(screen),
		urlcmd.Command(pick, sh),
		watch.Command(pick, sh),
		worktree.Command(pick, sh),
	)
	historycmd.AddCommands(root, pick, sh)
	groupCommands(root)
	setHelpNames(root)
	return root
}

func groupCommands(root *cobra.Command) {
	groups := []struct {
		group    cobra.Group
		commands []string
	}{
		{cobra.Group{ID: "navigation", Title: "Navigation:"}, []string{"go", "worktree", "tmux", "pr"}},
		{cobra.Group{ID: "files", Title: "Files:"}, []string{"open", "grep", "replace", "url"}},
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

func setHelpNames(root *cobra.Command) {
	for _, cmd := range root.Commands() {
		if len(cmd.Aliases) > 0 {
			cmd.Annotations = map[string]string{"helpName": cmd.Name() + " (" + strings.Join(cmd.Aliases, ", ") + ")"}
		}
	}
	const width = `{{$width := (index $cmds 0).NamePadding -}}
{{range $cmds -}}
  {{with .Annotations.helpName -}}
    {{if gt (len .) $width}}{{$width = len .}}{{end -}}
  {{end -}}
{{end -}}`
	usage := strings.Replace(root.UsageTemplate(), `{{$cmds := .Commands}}`, `{{$cmds := .Commands}}`+width, 1)
	const label = "rpad (or .Annotations.helpName .Name) $width"
	root.SetUsageTemplate(strings.ReplaceAll(usage, "rpad .Name .NamePadding", label))
}
