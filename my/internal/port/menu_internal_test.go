package port

import (
	"slices"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/docker"
)

func TestContainerActions(t *testing.T) {
	var actions []string
	var m menu
	for _, label := range []string{"web", "api"} {
		m.addContainer(t.Context(), &docker.PortMatch{
			Label: label, Mappings: "3000→80",
			Logs:  func() error { actions = append(actions, label+" logs"); return nil },
			Shell: func() error { actions = append(actions, label+" shell"); return nil },
		})
	}
	for _, e := range m.entries {
		if err := e.run(); err != nil {
			t.Fatal(err)
		}
	}
	if !slices.Equal(actions, []string{"web logs", "web shell", "api logs", "api shell"}) {
		t.Errorf("unexpected container actions: %v", actions)
	}
}
