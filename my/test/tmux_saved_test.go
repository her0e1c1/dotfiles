package cli_test

import (
	"maps"
	"slices"
	"strings"
	"testing"

	"github.com/BurntSushi/toml"
)

const savedFile = ".config/my/session.toml"

type savedWindow struct {
	Name   string   `toml:"name,omitempty"`
	Layout string   `toml:"layout,omitempty"`
	Panes  []string `toml:"panes"`
}

type savedSession struct {
	Path     string        `toml:"path"`
	Worktree bool          `toml:"worktree,omitempty"`
	Used     int64         `toml:"used"`
	Windows  []savedWindow `toml:"windows"`
}

func (m tmuxTest) saved() map[string]savedSession {
	m.t.Helper()
	entries := make(map[string]savedSession)
	if _, err := toml.Decode(readFile(m.t, m.home+"/"+savedFile), &entries); err != nil {
		m.t.Fatal(err)
	}
	return entries
}

func (m tmuxTest) savedNames() string {
	m.t.Helper()
	return strings.Join(slices.Sorted(maps.Keys(m.saved())), "\n")
}

func (m tmuxTest) writeSaved(entries map[string]savedSession) {
	m.t.Helper()
	data, err := toml.Marshal(entries)
	if err != nil {
		m.t.Fatal(err)
	}
	writeFile(m.t, m.home+"/"+savedFile, string(data))
}

const shapeFormat = "#{session_name}|#{window_index}|#{?automatic-rename,,#{window_name}}|" +
	"#{pane_index}|#{pane_current_path}|#{pane_width}x#{pane_height}+#{pane_left}+#{pane_top}"

func (m tmuxTest) shape() string {
	m.t.Helper()
	return m.cmd("list-panes", "-a", "-F", shapeFormat)
}

func (m tmuxTest) waitShape(want string) {
	m.t.Helper()
	for line := range strings.SplitSeq(want, "\n") {
		m.waitFor(line, "list-panes", "-a", "-F", shapeFormat)
	}
	checkEqual(m.t, m.shape(), want)
}

func TestTmuxSaveAndRestoreLayout(t *testing.T) {
	m := setupTmux(t)
	odd := m.home + "/Lee's 5% #} #{pid};"
	mkdir(t, odd)
	mkdir(t, "logs")
	m.cmd("new-session", "-d", "-x", "80", "-y", "23", "-s", "work ##{pid} 5%", "-c", m.home, "sleep", "90")
	m.cmd("split-window", "-c", m.home+"/logs", "sleep", "90")
	dir := strings.TrimSuffix(strings.ReplaceAll(odd, "#", "##"), ";") + `\;`
	m.cmd("split-window", "-h", "-l", "20", "-c", dir, "sleep", "90")
	m.cmd("new-window", "-n", "review ##{pid}\\;", "-c", m.home+"/logs", "sleep", "90")
	m.cmd("split-window", "-h", "-c", m.home, "sleep", "90")
	m.cmd("new-window", "-c", m.home, "sleep", "90")
	for range 4 {
		m.cmd("split-window", "-c", m.home, "sleep", "90")
		m.cmd("select-layout", "tiled")
	}
	m.waitFor(odd, "list-panes", "-a", "-F", "#{pane_current_path}")
	want := m.shape()
	checkEqual(t, runCLI(t, 0, "", "t", "save").out, "")
	entry := m.saved()["work #{pid} 5%"]
	checkEqual(t, entry.Path, m.home)
	checkEqual(t, strings.Join(entry.Windows[0].Panes, "\n"), m.home+"\n"+m.home+"/logs\n"+odd)
	checkEqual(t, entry.Windows[1].Name, "review #{pid};")
	m.cmd("kill-server")
	m.client("work #{pid} 5%", "my", "t", "restore")
	m.waitShape(want)
}

func TestTmuxAddRestoresSavedWindows(t *testing.T) {
	m := setupTmuxShop(t)
	mkdir(t, "shop/src")
	t.Chdir("shop")
	m.client("shop", "my", "t", "add", ".")
	m.cmd("rename-session", "-t", "shop", "store")
	m.cmd("split-window", "-t", "store", "-c", m.home+"/shop/src")
	m.waitFor(m.home+"/shop/src", "list-panes", "-a", "-F", "#{pane_current_path}")
	runCLI(t, 0, "", "t", "save")
	want := m.shape()
	m.cmd("kill-server")
	m.client("store", "my", "t", "add", ".")
	m.waitShape(want)
	checkEqual(t, m.worktree("store"), m.home+"/shop")
}

func TestTmuxSaveReplacesRenamedAndKeepsClosed(t *testing.T) {
	m := setupTmux(t)
	m.session("old", m.home)
	m.session("closed", m.home)
	runCLI(t, 0, "", "t", "save")
	m.cmd("rename-session", "-t", "old", "new")
	m.cmd("kill-session", "-t", "closed")
	runCLI(t, 0, "", "t", "save")
	checkEqual(t, m.savedNames(), "closed\nnew")
	m.cmd("kill-server")
	runCLI(t, 0, "", "t", "save")
	checkEqual(t, m.savedNames(), "closed\nnew")
	writeFile(t, savedFile, "[broken")
	m.session("other", m.home)
	checkContains(t, runCLI(t, 1, "", "t", "save").err, "session.toml")
	checkEqual(t, readFile(t, savedFile), "[broken")
}

func TestTmuxRestoreMostRecentlyUsed(t *testing.T) {
	m := setupTmux(t)
	mkdir(t, "web")
	m.writeSaved(map[string]savedSession{
		"api": {Path: m.home, Used: 10},
		"web": {Path: m.home + "/web", Used: 20, Windows: []savedWindow{
			{Panes: []string{m.home + "/gone", m.home + "/web"}},
		}},
		"gone": {Path: m.home + "/gone", Used: 30},
	})
	m.client("web", "my", "t", "restore")
	checkEqual(t, m.cmd("list-sessions", "-F", "#{session_name}"), "api\nweb")
	m.waitFor(m.home+"/web", "display-message", "-pt", "web:.{top}", "#{pane_current_path}")
	checkEqual(t, m.cmd("list-panes", "-t", "web", "-F", "#{pane_current_path}"), m.home+"/web\n"+m.home+"/web")
}
