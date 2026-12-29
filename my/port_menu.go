package main

import (
	"context"
	"fmt"
	"path/filepath"
	"strings"
	"time"
)

type portMenu struct {
	overview []string
	entries  []portEntry
}

type portEntry struct {
	label   string
	details []string
	run     func() error
}

func choosePortAction(ctx context.Context, number string) error {
	pids, err := listenerPIDs(ctx, number)
	containers := portContainers(ctx, number)
	if err != nil && len(containers) == 0 {
		return err
	}

	var menu portMenu
	menu.add("open", portURL(number), nil, func() error { return openPort(ctx, number) })
	for i := range containers {
		menu.addContainer(ctx, &containers[i])
	}
	for _, pid := range pids {
		menu.addListener(ctx, pid)
	}
	menu.add("copy", portURL(number), nil, func() error {
		return copyToClipboard(ctx, strings.NewReader(portURL(number)))
	})
	i, err := pickIndex(ctx, menu.rows(), "TCP "+number, "--delimiter", `\t`, "--with-nth=1",
		"--preview", `printf '%s\n' {2..} | tr '\t' '\n'`, "--preview-window", "down,40%,wrap")
	if err != nil || i < 0 {
		return err
	}
	return menu.entries[i].run()
}

func portContainers(ctx context.Context, number string) []dockerContainer {
	const lookupTimeout = 2 * time.Second
	ctx, cancel := context.WithTimeout(ctx, lookupTimeout)
	defer cancel()
	target, err := inspectDockerTarget(ctx)
	if err != nil || !target.local() {
		return nil
	}
	containers, err := runningContainers(ctx, quietOutput)
	if err != nil {
		return nil
	}
	var matches []dockerContainer
	for i := range containers {
		c := &containers[i]
		if ports := c.localPorts(number); len(ports) > 0 {
			c.ports = ports
			matches = append(matches, *c)
		}
	}
	return matches
}

func (m *portMenu) add(action, target string, details []string, run func() error) {
	m.entries = append(m.entries, portEntry{fmt.Sprintf("%-6s %s", action, target), details, run})
}

func (m *portMenu) rows() []string {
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
	if !filepath.IsAbs(path) || !directory(path) {
		return nil
	}
	details := []string{fmt.Sprintf("%-9s %q", label, path)}
	if branch, err := quietOutput(ctx, "git", "-C", path, "branch", "--show-current"); err == nil && branch != "" {
		details = append(details, "Branch    "+branch)
	}
	return details
}

func (m *portMenu) addDirectory(target string, details []string, path string) {
	m.add("cd", target, details, func() error { return changeDirectory(path, false) })
}

func (m *portMenu) addContainer(ctx context.Context, c *dockerContainer) {
	target := c.name
	if c.service != "" {
		target = c.service + " (" + c.name + ")"
	}
	details := []string{"Docker    " + target + "  " + strings.Join(portMappings(c.ports), ", ")}
	if project := directoryDetails(ctx, "Project", c.directory); project != nil {
		details = append(details, project...)
		m.addDirectory(target, details, c.directory)
	}
	m.add("logs", target, details, func() error { return c.logs(ctx, "") })
	m.add("shell", target, details, func() error { return c.shell(ctx) })
	m.overview = append(m.overview, details...)
}

func (m *portMenu) addListener(ctx context.Context, pid string) {
	target := "PID " + pid
	if name, err := quietOutput(ctx, "ps", "-p", pid, "-o", "comm="); err == nil {
		target += "  " + strings.Join(strings.Fields(name), " ")
	}
	details := []string{"Process   " + target}
	path := listenerCWD(ctx, pid)
	if cwd := directoryDetails(ctx, "CWD", path); cwd != nil {
		details = append(details, cwd...)
		m.addDirectory(target, details, path)
	}
	m.overview = append(m.overview, details...)
}
