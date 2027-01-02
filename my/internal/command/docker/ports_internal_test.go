package docker

import (
	"slices"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/docker"
)

func TestPublished(t *testing.T) {
	got := published(docker.Target{}, []container{
		{name: "remote", ports: []port{{Mapping{3000, 80}, false}}},
		{
			name: "web-1", service: "shop/web", directory: "/src/shop",
			ports: []port{{Mapping{3000, 80}, true}, {Mapping{3000, 81}, false}, {Mapping{4000, 90}, true}},
		},
	})
	if len(got) != 2 || got[0].Name != "remote" || len(got[0].Ports) != 0 {
		t.Fatalf("unexpected containers: %+v", got)
	}
	web := got[1]
	if web.Name != "web-1" || web.Label != "shop/web (web-1)" || web.Directory != "/src/shop" ||
		!slices.Equal(web.Ports, []Mapping{{3000, 80}, {4000, 90}}) {
		t.Errorf("unexpected container: %+v", web)
	}
}
