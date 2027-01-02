package docker

import (
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/docker"
	"github.com/her0e1c1/dotfiles/my/internal/util/list"
)

func TestDockerProject(t *testing.T) {
	root := t.TempDir()
	inner := filepath.Join(root, "app-dev")
	link := filepath.Join(root, "checkout")
	if err := os.MkdirAll(filepath.Join(inner, "src"), 0o700); err != nil {
		t.Fatal(err)
	}
	if err := os.Symlink(inner, link); err != nil {
		t.Fatal(err)
	}
	sibling := filepath.Join(root, "app")
	if err := os.Mkdir(sibling, 0o700); err != nil {
		t.Fatal(err)
	}
	containers := []container{
		{name: "standalone"},
		{name: "root", directory: root},
		{name: "api", directory: inner},
		{name: "other", directory: sibling},
		{name: "db", directory: link},
	}
	markProject(containers, filepath.Join(link, "src"))
	got := make([]string, len(containers))
	for i := range containers {
		got[i] = containers[i].name
		if containers[i].here {
			got[i] = "*" + got[i]
		}
	}
	if !slices.Equal(got, []string{"*api", "*db", "standalone", "root", "other"}) {
		t.Errorf("container order = %v", got)
	}
	markProject(containers, root)
	if containers[0].name != "root" || !containers[0].here || containers[1].here {
		t.Errorf("parent project selection = %+v", containers)
	}
}

func TestDockerRows(t *testing.T) {
	home := t.TempDir()
	t.Setenv("HOME", home)
	containers := []container{
		{
			name: "web-1", service: "shop/web", state: "running", health: "healthy", here: true,
			ports: []port{{Mapping{3000, 8080}, true}},
		},
		{name: "cache", state: "running"},
		{name: "db", state: "running", directory: filepath.Join(home, "shop")},
		{
			name: "nvim-1", state: "running", workdir: filepath.Join(home, "notes", "sub"),
			mounts: []docker.Mount{
				{Type: "bind", Source: filepath.Join(home, "notes"), Destination: filepath.Join(home, "notes")},
			},
		},
		{
			name: "tool", state: "running", workdir: "/app",
			mounts: []docker.Mount{{Type: "bind", Source: home, Destination: "/app"}},
		},
	}
	table, err := newContainerTable(t.Context(), containers)
	if err != nil {
		t.Fatal(err)
	}
	header, rows := list.Format(table)
	if len(rows) != 5 || strings.Contains(header+strings.Join(rows, ""), "\t") {
		t.Fatalf("unexpected columns: %q, %q", header, rows)
	}
	if strings.Join(strings.Fields(header), " ") != "PROJECT/SERVICE PORTS STATUS BRANCH CONTAINER PWD" ||
		strings.Join(strings.Fields(rows[0]), " ") != "* shop/web 3000→8080 healthy - web-1 -" ||
		strings.Join(strings.Fields(rows[1]), " ") != "- - running - cache -" ||
		strings.Join(strings.Fields(rows[2]), " ") != "- - running - db ~/shop" ||
		strings.Join(strings.Fields(rows[3]), " ") != "- - running - nvim-1 ~/notes/sub" ||
		strings.Join(strings.Fields(rows[4]), " ") != "- - running - tool -" {
		t.Errorf("unexpected table: %s\n%s", header, strings.Join(rows, "\n"))
	}
}

func TestDockerUptime(t *testing.T) {
	now := time.Date(2026, 2, 3, 4, 5, 6, 0, time.UTC)
	c := container{state: "running", started: "2026-02-03T03:02:01.123Z"}
	if got := c.uptime(now); got != "1h3m4s" {
		t.Errorf("uptime = %q", got)
	}
	c.state = "exited"
	if got := c.uptime(now); got != "-" {
		t.Errorf("exited uptime = %q", got)
	}
}
