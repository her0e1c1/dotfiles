package main

import (
	"context"
	"fmt"
	"path/filepath"
	"strings"
	"time"
)

type portMenu struct {
	header  []string
	rows    []string
	actions []func() error
}

func choosePortAction(ctx context.Context, number string) error {
	pids, err := listenerPIDs(ctx, number)
	containers := portContainers(ctx, number)
	if err != nil && len(containers) == 0 {
		return err
	}

	var menu portMenu
	menu.add("open", portURL(number), func() error { return openPort(ctx, "open", number) })
	for i := range containers {
		menu.addContainer(ctx, &containers[i], number)
	}
	for _, pid := range pids {
		menu.addListener(ctx, pid)
	}
	menu.add("copy", portURL(number), func() error {
		return copyToClipboard(ctx, strings.NewReader(portURL(number)))
	})
	i, err := pickIndex(ctx, menu.rows, "TCP "+number, "--header", strings.Join(menu.header, "\n"))
	if err != nil || i < 0 {
		return err
	}
	return menu.actions[i]()
}

func portContainers(ctx context.Context, number string) []dockerContainer {
	const lookupTimeout = 2 * time.Second
	ctx, cancel := context.WithTimeout(ctx, lookupTimeout)
	defer cancel()
	if !localDocker(ctx) {
		return nil
	}
	containers, err := runningContainers(ctx, quietOutput)
	if err != nil {
		return nil
	}
	var matches []dockerContainer
	for _, c := range containers {
		if ports := c.localPorts(number); len(ports) > 0 {
			c.ports = ports
			matches = append(matches, c)
		}
	}
	return matches
}

func (m *portMenu) add(action, target string, run func() error) {
	m.rows = append(m.rows, fmt.Sprintf("%-6s %s", action, target))
	m.actions = append(m.actions, run)
}

func (m *portMenu) addDirectory(ctx context.Context, label, target, path string) {
	if !filepath.IsAbs(path) || !directory(path) {
		return
	}
	m.header = append(m.header, fmt.Sprintf("%-9s %q", label, path))
	if branch, err := quietOutput(ctx, "git", "-C", path, "branch", "--show-current"); err == nil && branch != "" {
		m.header = append(m.header, "Branch    "+branch)
	}
	m.add("cd", target, func() error { return changeDirectory(path, false) })
}

func (m *portMenu) addContainer(ctx context.Context, c *dockerContainer, number string) {
	target := c.name
	if c.service != "" {
		target = c.service + " (" + c.name + ")"
	}
	m.header = append(m.header, "Docker    "+target+"  "+strings.Join(portMappings(c.ports), ", "))
	m.addDirectory(ctx, "Project", target, c.directory)
	for _, action := range []string{"logs", "shell"} {
		m.add(action, target, func() error { return c.perform(ctx, action, number) })
	}
}

func (m *portMenu) addListener(ctx context.Context, pid string) {
	target := "PID " + pid
	if name, err := quietOutput(ctx, "ps", "-p", pid, "-o", "comm="); err == nil {
		target += "  " + strings.Join(strings.Fields(name), " ")
	}
	m.header = append(m.header, "Process   "+target)
	m.addDirectory(ctx, "CWD", target, listenerCWD(ctx, pid))
}
