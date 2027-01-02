package tmux

import (
	"slices"
	"strings"
	"testing"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/util/list"
)

func TestTmuxSessionRows(t *testing.T) {
	const data = "$1\tshop%25\t/src/one%09two\t42\t2\t2\t3600\tvim\t\n" +
		"$1\tshop%25\t/src/one%09two\t42\t2\t2\t3600\tvim\t/tmp/a%25\n" +
		"$1\tshop%25\t/src/one%09two\t42\t2\t2\t3600\tsh\t\n" +
		"$2\treview%0A2\t\t42\t1\t0\t0\t\t/tmp"
	sessions, err := parseSessions(data)
	if err != nil || len(sessions) != 2 {
		t.Fatalf("sessions = %+v, %v", sessions, err)
	}
	if sessions[0].path != "/src/one\ttwo" || sessions[0].server != "42" || sessions[0].cwd != "/tmp/a%" {
		t.Fatalf("lost session identity: %+v", sessions[0])
	}
	_, rows := list.Format(sessionTable{sessions, "$1", time.Unix(3600, 0)})
	for i := range rows {
		rows[i] = strings.Join(strings.Fields(rows[i]), " ")
	}
	want := []string{"* shop% attached 2 now vim, sh", `review\n2 detached 1 1h ago -`}
	if !slices.Equal(rows, want) {
		t.Errorf("rows = %q, want %q", rows, want)
	}
}

func TestDetachedSessions(t *testing.T) {
	sessions := detachedSessions([]session{
		{id: "$1", activity: 100},
		{id: "$2", activity: 20, attached: true},
		{id: "$3", activity: 50},
		{id: "$4", activity: 50},
	})
	if len(sessions) != 3 || sessions[0].id != "$3" || sessions[1].id != "$4" || sessions[2].id != "$1" {
		t.Errorf("want only detached sessions, oldest first with stable ties, got %+v", sessions)
	}
}

func TestLastActivity(t *testing.T) {
	for age, want := range map[time.Duration]string{
		-time.Second: "now", 59 * time.Second: "now", time.Minute: "1m ago",
		59 * time.Minute: "59m ago", time.Hour: "1h ago", 24 * time.Hour: "1d ago",
	} {
		if got := lastActivity(age); got != want {
			t.Errorf("lastActivity(%s) = %q, want %q", age, got, want)
		}
	}
}
