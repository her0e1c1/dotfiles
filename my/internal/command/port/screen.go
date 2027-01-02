package port

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"io"
	"os"
	"os/exec"
	"path/filepath"
	"slices"
	"strconv"
	"strings"
	"syscall"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/lsof"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/system"
	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/command/docker"
	"github.com/her0e1c1/dotfiles/my/internal/util/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/util/list"
	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
	"github.com/samber/lo"
)

const (
	stopKey  fzf.KeyName = "ctrl-k"
	logsKey  fzf.KeyName = "ctrl-v"
	shellKey fzf.KeyName = "ctrl-s"
	cdKey    fzf.KeyName = "ctrl-d"
)

const hiddenHint = "show them with --all"

type Route struct {
	URL, Container string
	Port           tcp.Port
}

type Screen struct {
	Pick   fzf.Picker
	Shell  shell.Shell
	Routes func(context.Context) []Route
	All    bool
}

type group int

const (
	managed group = iota
	project
	other
)

type row struct {
	group                     group
	port                      tcp.Port
	name, url, pid            string
	command, directory, where string
	container                 *docker.Published
	mapping                   string
	app                       bool
}

func (s Screen) Show(ctx context.Context, port tcp.Port) error {
	stopped := false
	for {
		rows, hidden, err := s.visible(ctx, port)
		if err != nil {
			return err
		}
		if len(rows) == 0 {
			if stopped {
				return nil
			}
			return noListeners(port, hidden)
		}
		selected, key, err := s.choose(ctx, rows, hidden)
		switch {
		case stopped && fzf.Canceled(err):
			return nil
		case err != nil:
			return err
		case key != stopKey:
			return s.act(ctx, key, selected)
		}
		if err := stop(ctx, selected); err != nil {
			return err
		}
		stopped = true
	}
}

func (s Screen) PickPort(ctx context.Context) (tcp.Port, error) {
	rows, hidden, err := s.visible(ctx, 0)
	if err != nil {
		return 0, err
	}
	if len(rows) == 0 {
		return 0, noListeners(0, hidden)
	}
	header, lines := list.Format(portTable(rows))
	menu := fzf.Plain("TCP", "choose")
	menu.Caption, menu.KeepOrder = header, true
	result, err := s.Pick.Choose(ctx, lines, menu)
	if err != nil {
		return 0, err
	}
	return rows[result.Indices[0]].port, nil
}

func (s Screen) Print(ctx context.Context, out, errOut io.Writer, port tcp.Port) error {
	rows, hidden, err := s.visible(ctx, port)
	if err != nil {
		return err
	}
	if len(rows) == 0 {
		return noListeners(port, hidden)
	}
	if err = list.Write(out, portTable(rows)); err != nil || hidden == 0 {
		return err
	}
	_, err = fmt.Fprintf(errOut, "%d app ports hidden, %s\n", hidden, hiddenHint)
	return err
}

type portTable []row

func (t portTable) Header() []string {
	return []string{"PORT", "NAME", "WHERE", "URL", "OWNER"}
}

func (t portTable) Rows() [][]string {
	rows := make([][]string, len(t))
	for i := range t {
		owner := t[i].owner()
		if c := t[i].container; c != nil {
			owner = c.Name
		}
		rows[i] = append(t[i].head(), t[i].url, owner)
	}
	return rows
}

func (s Screen) visible(ctx context.Context, port tcp.Port) ([]row, int, error) {
	rows, err := s.rows(ctx, port)
	total := len(rows)
	if !s.All && port == 0 {
		rows = slices.DeleteFunc(rows, func(r row) bool { return r.app })
	}
	return rows, total - len(rows), err
}

func noListeners(port tcp.Port, hidden int) error {
	if port != 0 {
		return fmt.Errorf("my port: no visible listener on TCP port %s", port)
	}
	if hidden > 0 {
		return errors.New("my port: only app ports are listening, " + hiddenHint)
	}
	return errors.New("my port: no visible TCP listeners")
}

func (s Screen) choose(ctx context.Context, rows []row, hidden int) ([]row, fzf.KeyName, error) {
	lines := list.Align(lo.Map(rows, func(r row, _ int) []string { return r.head() }))
	for i := range lines {
		lines[i] += "\t" + rows[i].details()
	}
	menu := fzf.Plain("TCP", "open")
	if hidden > 0 {
		menu.Caption = fmt.Sprintf("%d app ports hidden, %s", hidden, hiddenHint)
	}
	menu.Keys = []fzf.Key{
		fzf.Bind(stopKey, "stop"), fzf.Bind(logsKey, "logs"),
		fzf.Bind(shellKey, "shell"), fzf.Bind(cdKey, "cd"),
	}
	menu.Copy = "URL"
	menu.Multi, menu.KeepOrder, menu.FullScreen = true, true, true
	menu.Preview = fzf.Details()
	result, err := s.Pick.Choose(ctx, lines, menu)
	if err != nil {
		return nil, "", err
	}
	return lo.Map(result.Indices, func(index, _ int) row { return rows[index] }), result.Key, nil
}

func (s Screen) act(ctx context.Context, key fzf.KeyName, selected []row) error {
	r := &selected[0]
	switch key {
	case logsKey, shellKey:
		return useContainer(ctx, key, r)
	case cdKey:
		if r.directory == "" {
			return fmt.Errorf("my port: unknown working directory for %s", r.name)
		}
		return s.Shell.ChangeDirectory(ctx, r.directory)
	case fzf.CopyKey:
	}
	return useURLs(ctx, key, selected)
}

func useContainer(ctx context.Context, key fzf.KeyName, r *row) error {
	if r.container == nil {
		return fmt.Errorf("my port: TCP port %s is not a Docker container", r.port)
	}
	if key == logsKey {
		return r.container.Logs(ctx)
	}
	return r.container.Shell(ctx)
}

func useURLs(ctx context.Context, key fzf.KeyName, selected []row) error {
	urls := lo.Map(selected, func(r row, _ int) string { return r.url })
	if key == fzf.CopyKey {
		return desktop.Copy(ctx, strings.NewReader(strings.Join(urls, "\n")))
	}
	for _, url := range urls {
		if err := desktop.OpenURL(ctx, url); err != nil {
			return err
		}
	}
	return nil
}

func forwardsContainers(command string) bool {
	return slices.ContainsFunc([]string{"com.docke", "docker", "OrbStack", "vpnkit", "limactl"}, func(name string) bool {
		return strings.HasPrefix(command, name)
	})
}

func stop(ctx context.Context, selected []row) error {
	done := map[string]bool{}
	for i := range selected {
		r := &selected[i]
		target, run := r.pid, stopProcess
		if r.container != nil {
			target, run = r.container.Name, stopContainer
		}
		if done[target] {
			continue
		}
		done[target] = true
		if err := run(ctx, r); err != nil {
			return err
		}
	}
	return nil
}

func stopContainer(ctx context.Context, r *row) error {
	return r.container.Stop(ctx)
}

func stopProcess(ctx context.Context, r *row) error {
	if forwardsContainers(r.command) {
		return fmt.Errorf("my port: %s forwards container ports. Stop the container with my docker", r.command)
	}
	pid, err := strconv.Atoi(r.pid)
	if err != nil || pid <= 0 {
		return fmt.Errorf("my port: invalid listener PID %q", r.pid)
	}
	if err := system.Kill(ctx, "TERM", r.pid); err != nil {
		return err
	}
	waitForExit(ctx, pid)
	return nil
}

func waitForExit(ctx context.Context, pid int) {
	const timeout, interval = 2 * time.Second, 50 * time.Millisecond
	deadline := time.Now().Add(timeout)
	for syscall.Kill(pid, 0) == nil && time.Now().Before(deadline) && ctx.Err() == nil {
		time.Sleep(interval)
	}
}

func (s Screen) rows(ctx context.Context, port tcp.Port) ([]row, error) {
	items, err := lsof.Listeners(ctx, process.QuietOutput)
	containers := docker.PublishedContainers(ctx)
	if exit, ok := errors.AsType[*exec.ExitError](err); err != nil && (!ok || exit.ExitCode() != 1) {
		return nil, err
	}
	routes := s.Routes(ctx)
	rows := containerRows(containers, routes)
	published := map[tcp.Port]bool{}
	for i := range rows {
		published[rows[i].port] = true
	}
	items = slices.DeleteFunc(items, func(l lsof.Listener) bool {
		return published[l.Port] && (forwardsContainers(l.Command) || l.Command == "ssh")
	})
	rows = append(rows, hostRows(ctx, items, routes)...)
	if port != 0 {
		rows = slices.DeleteFunc(rows, func(r row) bool { return r.port != port })
	}
	describeDirectories(ctx, rows)
	slices.SortStableFunc(rows, func(a, b row) int {
		return cmp.Or(cmp.Compare(a.group, b.group), cmp.Compare(a.port, b.port), cmp.Compare(a.name, b.name))
	})
	return slices.CompactFunc(rows, func(a, b row) bool {
		return slices.Equal(a.head(), b.head()) && a.details() == b.details()
	}), nil
}

func containerRows(containers []docker.Published, routes []Route) []row {
	var rows []row
	for i := range containers {
		c := &containers[i]
		routed := map[tcp.Port]bool{}
		for _, route := range routes {
			if route.Container != c.Name {
				continue
			}
			port := publishedPort(c, route.Port)
			routed[port] = true
			rows = append(rows, containerRow(c, port, route.URL, "traefik → "+route.Port.String()))
		}
		for _, m := range c.Ports {
			if !routed[m.Host] {
				rows = append(rows, containerRow(c, m.Host, tcp.URL(m.Host), m.String()))
			}
		}
	}
	return rows
}

func publishedPort(c *docker.Published, target tcp.Port) tcp.Port {
	for _, m := range c.Ports {
		if m.Target == target {
			return m.Host
		}
	}
	return target
}

func containerRow(c *docker.Published, port tcp.Port, url, mapping string) row {
	var r row
	r.group, r.name, r.directory, r.container = managed, c.Label, c.Directory, c
	r.port, r.url, r.mapping = port, url, mapping
	return r
}

func hostRows(ctx context.Context, items []lsof.Listener, routes []Route) []row {
	if len(items) == 0 {
		return nil
	}
	pids := lo.Map(items, func(l lsof.Listener, _ int) string { return l.PID })
	slices.Sort(pids)
	joined := strings.Join(slices.Compact(pids), ",")
	paths := lsof.PartialPaths(ctx, joined)
	commands := system.Commands(ctx, joined)
	var rows []row
	for _, l := range items {
		var r row
		r.group, r.port, r.pid, r.command = other, l.Port, l.PID, l.Command
		r.name, r.mapping = processName(l.Command, commands[l.PID]), commands[l.PID]
		r.url, r.directory = tcp.URL(l.Port), paths[l.PID]
		for _, route := range routes {
			if route.Container == "" && route.Port == l.Port {
				r.group, r.url = managed, route.URL
				rows = append(rows, r)
			}
		}
		if r.group != managed {
			rows = append(rows, r)
		}
	}
	return rows
}

func processName(name, command string) string {
	if strings.Contains(command, ".app/") {
		return name
	}
	const words, width = 3, 40
	var short []string
	for word := range strings.FieldsSeq(command) {
		if strings.HasPrefix(word, "-") || len(short) == words {
			break
		}
		short = append(short, filepath.Base(word))
	}
	full := []rune(cmp.Or(strings.Join(short, " "), name))
	return string(full[:min(len(full), width)])
}

func describeDirectories(ctx context.Context, rows []row) {
	found := map[string]location{}
	for i := range rows {
		r := &rows[i]
		if filepath.IsAbs(r.directory) {
			at, ok := found[r.directory]
			if !ok {
				at = describe(ctx, r.directory)
				found[r.directory] = at
			}
			r.where = at.name
			if r.group == other && at.project {
				r.group = project
			}
		}
		r.app = r.group == other && (r.directory == "/" || strings.HasPrefix(r.mapping, "/Applications/"))
		if !filepath.IsAbs(r.directory) || !fsutil.Directory(r.directory) {
			r.directory = ""
		}
	}
}

type location struct {
	name    string
	project bool
}

func describe(ctx context.Context, directory string) location {
	name := filepath.Base(directory)
	if name == ".devcontainer" {
		name = filepath.Base(filepath.Dir(directory))
	}
	if !fsutil.Directory(directory) {
		return location{name + " (deleted)", true}
	}
	root, err := git.QuietRootAt(ctx, directory)
	if err != nil || root == "" {
		if directory == "/" || directory == os.Getenv("HOME") {
			name = ""
		}
		return location{name, false}
	}
	name = filepath.Base(root)
	if branch, err := git.QuietCurrentBranchAt(ctx, root); err == nil && branch != "" {
		name += " (" + branch + ")"
	}
	return location{name, true}
}

func (r *row) head() []string {
	return []string{r.port.String(), r.name, r.where}
}

func (r *row) owner() string {
	if r.container != nil {
		return r.container.Label
	}
	return "PID " + r.pid
}

func (r *row) details() string {
	kind := "Command"
	if r.container != nil {
		kind = "Docker"
	}
	cwd := cli.UnavailableLabel
	if r.directory != "" {
		cwd = fmt.Sprintf("%q", r.directory)
	}
	details := []string{
		"Owner     " + r.owner(),
		fmt.Sprintf("%-9s %s", kind, r.mapping),
		"URL       " + r.url,
		"CWD       " + cwd,
	}
	return strings.Join(details, "\t")
}
