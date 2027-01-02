package docker

import "testing"

func TestPortMatches(t *testing.T) {
	containers := []container{
		{name: "remote", ports: []port{{"3000", "80", false}}},
		{
			name: "web-1", service: "shop/web", directory: "/src/shop",
			ports: []port{{"3000", "80", true}, {"3000", "81", false}, {"4000", "90", true}},
		},
		{name: "local", ports: []port{{"3000", "8080", true}}},
	}
	got := portMatches(t.Context(), containers, "3000")
	if len(got) != 2 || got[0].Label != "shop/web (web-1)" || got[0].Directory != "/src/shop" ||
		got[0].Mappings != "3000→80" || got[1].Label != "local" || got[1].Mappings != "3000→8080" {
		t.Fatalf("unexpected matches for 3000: %+v", got)
	}
	other := portMatches(t.Context(), containers, "4000")
	if len(other) != 1 || other[0].Mappings != "4000→90" {
		t.Errorf("lookup for 3000 changed the available ports: %+v", other)
	}
}
