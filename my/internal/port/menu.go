package port

import (
	"context"
	"fmt"
	"path/filepath"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/docker"
	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/git"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/her0e1c1/dotfiles/my/internal/tcp"
)

type menu struct {
	sh       shell.Shell
	overview []string
	entries  []entry
}

type entry struct {
	label   string
	details []string
	run     func() error
}

func ChooseAction(ctx context.Context, pick picker.Picker, sh shell.Shell, number string) error {
	pids, err := listenerPIDs(ctx, number)
	containers := docker.ForPort(ctx, number)
	if err != nil && len(containers) == 0 {
		return err
	}

	var m menu
	m.sh = sh
	m.add("open", tcp.URL(number), nil, func() error { return tcp.Open(ctx, number) })
	for i := range containers {
		m.addContainer(ctx, &containers[i])
	}
	for _, pid := range pids {
		m.addListener(ctx, pid)
	}
	m.add("copy", tcp.URL(number), nil, func() error {
		return desktop.Copy(ctx, strings.NewReader(tcp.URL(number)))
	})
	options := picker.Plain("TCP " + number)
	options.Preview = picker.Details()
	index, err := pick.Index(ctx, m.rows(), options)
	if err != nil {
		return err
	}
	return m.entries[index].run()
}

func (m *menu) add(action, target string, details []string, run func() error) {
	m.entries = append(m.entries, entry{fmt.Sprintf("%-6s %s", action, target), details, run})
}

func (m *menu) rows() []string {
	rows := make([]string, len(m.entries))
	for i, e := range m.entries {
		details := e.details
		if details == nil {
			details = m.overview
		}
		rows[i] = e.label + "\t" + strings.Join(details, "\t")
	}
	return rows
}

func directoryDetails(ctx context.Context, label, path string) []string {
	if !filepath.IsAbs(path) || !fsutil.Directory(path) {
		return nil
	}
	details := []string{fmt.Sprintf("%-9s %q", label, path)}
	if branch, err := git.QuietCurrentBranchAt(ctx, path); err == nil && branch != "" {
		details = append(details, "Branch    "+branch)
	}
	return details
}

func (m *menu) addDirectory(ctx context.Context, target string, details []string, path string) {
	m.add("cd", target, details, func() error { return m.sh.ChangeDirectory(ctx, path) })
}

func (m *menu) addContainer(ctx context.Context, c *docker.PortMatch) {
	details := []string{"Docker    " + c.Label + "  " + c.Mappings}
	if project := directoryDetails(ctx, "Project", c.Directory); project != nil {
		details = append(details, project...)
		m.addDirectory(ctx, c.Label, details, c.Directory)
	}
	m.add("logs", c.Label, details, c.Logs)
	m.add("shell", c.Label, details, c.Shell)
	m.overview = append(m.overview, details...)
}

func (m *menu) addListener(ctx context.Context, pid string) {
	target := "PID " + pid
	if name, err := process.QuietOutput(ctx, "ps", "-p", pid, "-o", "comm="); err == nil {
		target += "  " + strings.Join(strings.Fields(name), " ")
	}
	details := []string{"Process   " + target}
	path := listenerCWD(ctx, pid)
	if cwd := directoryDetails(ctx, "CWD", path); cwd != nil {
		details = append(details, cwd...)
		m.addDirectory(ctx, target, details, path)
	}
	m.overview = append(m.overview, details...)
}
