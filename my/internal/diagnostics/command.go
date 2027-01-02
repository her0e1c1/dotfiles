package diagnostics

import (
	"context"
	"encoding/json"
	"fmt"
	"maps"
	"os"
	"slices"
	"strconv"
	"strings"
	"sync"
	"time"
	"unicode"

	"github.com/her0e1c1/dotfiles/my/internal/list"

	"github.com/spf13/cobra"
)

type options struct{ json, all bool }

func AddCommands(root *cobra.Command) {
	var o options
	info := &cobra.Command{
		Use: "info", Aliases: []string{"i"}, Short: "Show the current development environment and network",
		Long: `Show local system, workspace and network settings.
With --all, include Git identity, tool versions and public IP details from IPinfo
(with ipify fallback). Run doctor separately to check required commands.`,
		Args: cobra.NoArgs, RunE: o.summary,
	}
	info.PersistentFlags().BoolVar(&o.json, "json", false, "Print JSON")
	info.Flags().BoolVarP(&o.all, "all", "a", false, "Include details and query the public IP")
	info.AddCommand(
		&cobra.Command{Use: "env", Short: "Show mise, Git, Docker, tmux and proxy settings", Args: cobra.NoArgs, RunE: o.env},
		&cobra.Command{
			Use: "doctor", Short: "Check that the tools my uses are available",
			Args: cobra.NoArgs, RunE: o.doctor,
		},
		&cobra.Command{
			Use: "tools [TOOL...]", Short: "Show paths and versions of known tools",
			Args: cobra.OnlyValidArgs, ValidArgs: toolNames(), RunE: o.tools,
		},
		o.detail("system", "Show host, OS, CPU, memory and disk space", systemInfo),
		o.detail("git", "Show worktree, tracking status, last commit and Git identity", gitInfo),
		ipCommand(&o.json),
	)
	root.AddCommand(info)
}

type fields map[string]string

func (o *options) detail(name, short string, read func(context.Context) fields) *cobra.Command {
	return &cobra.Command{Use: name, Short: short, Args: cobra.NoArgs, RunE: func(cmd *cobra.Command, _ []string) error {
		data := read(cmd.Context())
		if o.json {
			return writeJSON(data)
		}
		return data.render()
	}}
}

func writeJSON(value any) error { return json.NewEncoder(os.Stdout).Encode(value) }

func safeText(value string) string {
	if strings.ContainsFunc(value, unicode.IsControl) {
		return strconv.Quote(value)
	}
	return value
}

func (data fields) render() error {
	rows := make([][]string, 0, len(data))
	for _, key := range slices.Sorted(maps.Keys(data)) {
		rows = append(rows, []string{key, data[key]})
	}
	return printAligned(rows)
}

func printAligned(rows [][]string) error {
	for _, line := range list.Align(rows) {
		if _, err := fmt.Println(line); err != nil {
			return err
		}
	}
	return nil
}

type report struct {
	System fields       `json:"system"`
	Env    fields       `json:"env"`
	Git    fields       `json:"git,omitempty"`
	Tools  toolVersions `json:"tools,omitempty"`
	IP     ipInfo       `json:"ip"`
}

func (o *options) summary(cmd *cobra.Command, _ []string) error {
	ctx := cmd.Context()
	const timeout = 3 * time.Second
	local, cancel := context.WithTimeout(ctx, timeout)
	defer cancel()
	var data report
	var status error
	var wg sync.WaitGroup
	wg.Go(func() { data.Env = environment(local) })
	if o.all {
		wg.Go(func() { data.System = systemInfo(local) })
		wg.Go(func() { data.Git = gitInfo(local) })
		wg.Go(func() { data.Tools = versions(ctx, toolNames()) })
		data.IP, status = currentIP(ctx)
	} else {
		data.System = hostInfo()
		data.IP = ipInfo{"local_ip": nil}
		if address, err := localIP(ctx); err == nil {
			data.IP["local_ip"] = address
		}
	}
	wg.Wait()
	if o.json {
		if err := writeJSON(data); err != nil {
			return err
		}
	} else if err := data.render(); err != nil {
		return err
	}
	return status
}

func (data report) render() error {
	for _, section := range []struct {
		name    string
		render  func() error
		enabled bool
	}{
		{"system", data.System.render, true},
		{"env", data.Env.render, true},
		{"git", data.Git.render, data.Git != nil},
		{"tools", data.Tools.render, data.Tools != nil},
		{"ip", data.IP.printCurrent, true},
	} {
		if !section.enabled {
			continue
		}
		if _, err := fmt.Println("[" + section.name + "]"); err != nil {
			return err
		}
		if err := section.render(); err != nil {
			return err
		}
	}
	return nil
}
