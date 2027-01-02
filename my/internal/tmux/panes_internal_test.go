package tmux

import (
	"slices"
	"strings"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/list"

	"github.com/her0e1c1/dotfiles/my/internal/git"
)

func TestTmuxFields(t *testing.T) {
	const line = "$2:@10.%42\tname:2.1\t50%25\tsh\t/tmp/one%09two%0A%2509"
	want := []string{"$2:@10.%42", "name:2.1", "50%", "sh", "/tmp/one\ttwo\n%09"}
	fields, err := splitFields(line, len(want))
	if err != nil || !slices.Equal(fields, want) {
		t.Fatalf("tmuxFields = %q, %v, want %q", fields, err, want)
	}
	for _, invalid := range []string{"", "\tname", "$2\tbad%", "$2\tbad\tfield"} {
		if _, err := splitFields(invalid, 2); err == nil {
			t.Errorf("accepted invalid tmux output %q", invalid)
		}
	}
}

func TestWorktreeDirectory(t *testing.T) {
	for _, tc := range []struct{ root, path, want string }{
		{"/shop", "/shop", "."},
		{"/shop", "/shop/src/../test", "test"},
		{"/shop", "/shop/開発/画面 #1", "開発/画面 #1"},
		{"/shop", "/shop/..cache", "..cache"},
		{"/shop", "/shop-other/src", "/shop-other/src"},
		{"", "/tmp", "/tmp"},
		{"shop", "shop/src", "shop/src"},
		{"/shop", "", ""},
	} {
		if got := worktreeDirectory(tc.root, tc.path); got != tc.want {
			t.Errorf("worktreeDirectory(%q, %q) = %q, want %q", tc.root, tc.path, got, tc.want)
		}
	}
}

func TestTmuxPaneRows(t *testing.T) {
	panes := []pane{
		{
			target: "$0:@1.%42", location: "work:2.1", window: "test\tcase", command: "nvim",
			path: "/review/a/long/directory/pr-5\n\x1b", root: "/review", project: git.Project{Main: "/repos/shop"},
		},
		{location: "scratch:0.0", window: "outside", command: "sh", path: "/tmp"},
	}
	header, rows := list.Format(paneTable(panes))
	if got := strings.Join(strings.Fields(header), " "); got != "REPO BRANCH COMMAND LOCATION WINDOW DIR" {
		t.Errorf("header = %q", header)
	}
	for i := range rows {
		rows[i] = strings.Join(strings.Fields(rows[i]), " ")
	}
	want := []string{
		`shop (detached) nvim work:2.1 test\tcase a/long/directory/pr-5\n\x1b`,
		"- - sh scratch:0.0 outside /tmp",
	}
	if !slices.Equal(rows, want) {
		t.Errorf("rows = %q, want %q", rows, want)
	}
}
