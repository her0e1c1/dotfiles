package docker

import (
	"context"
	"testing"

	"github.com/google/go-cmp/cmp"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/docker"
)

func inspected(data string) docker.Reader {
	return func(_ context.Context, _ string, args ...string) (string, error) {
		if args[0] == "ps" {
			return "id", nil
		}
		return data, nil
	}
}

func TestDockerContainers(t *testing.T) {
	const data = `{"id":"c","name":"/web-2","state":"running","project":"store","service":"web",` +
		`"directory":"/src/My Project","ports":{"80/tcp":[{"HostIp":"127.0.0.1","HostPort":"3000"}]}}
{"id":"a","name":"/cache","state":"running","project":null,"ports":null}
{"id":"d","name":"/worker","state":"exited"}
{"id":"e","name":"/queue","state":"running","project":"jobs","service":"web\nworker"}
{"id":"b","name":"/web-1","state":"running","project":"store","service":"web","directory":"/src/My Project"}`
	got, err := loadContainers(t.Context(), inspected(data), false)
	if err != nil {
		t.Fatal(err)
	}
	want := []container{
		{id: "a", name: "cache", state: "running"},
		{id: "e", name: "queue", service: "jobs/web worker", state: "running"},
		{id: "b", name: "web-1", service: "store/web", directory: "/src/My Project", state: "running"},
		{
			id: "c", name: "web-2", service: "store/web", directory: "/src/My Project", state: "running",
			ports: []port{{Mapping{3000, 80}, true}},
		},
	}
	if diff := cmp.Diff(want, got, cmp.AllowUnexported(container{}, port{})); diff != "" {
		t.Fatal(diff)
	}
	if _, err := loadContainers(t.Context(), inspected(data+"\n{"), false); err == nil {
		t.Fatal("accepted incomplete Docker output")
	}
}

func TestDockerContainerStates(t *testing.T) {
	const data = `{"name":"/api","state":"running","health":"unhealthy","started":"2026-05-20T11:12:13Z",` +
		`"image":"app:dev","mounts":[{"Type":"bind","Source":"/src","Destination":"/app","RW":true}]}
{"name":"/db","state":"exited","exitCode":137,"health":"starting"}
{"name":"/job","state":"restarting","exitCode":1}`
	got, err := loadContainers(t.Context(), inspected(data), true)
	if err != nil {
		t.Fatal(err)
	}
	if len(got) != 3 || got[0].status() != "unhealthy" || got[1].status() != "exited (137)" ||
		got[2].status() != "restarting (1)" {
		t.Fatalf("unexpected container states: %+v", got)
	}
	wantMount := docker.Mount{Type: "bind", Source: "/src", Destination: "/app", RW: true}
	if got[0].started != "2026-05-20T11:12:13Z" || got[0].image != "app:dev" ||
		len(got[0].mounts) != 1 || got[0].mounts[0] != wantMount {
		t.Errorf("unexpected container details: %+v", got[0])
	}
}

func TestDockerPublishedPorts(t *testing.T) {
	got := publishedPorts(map[string][]docker.Binding{
		"80/tcp": {
			{HostIP: "0.0.0.0", HostPort: "3000"},
			{HostIP: "::", HostPort: "3000"},
			{HostIP: "::1", HostPort: "81"},
		},
		"443/tcp": {{HostIP: "192.0.2.1", HostPort: "9443"}},
		"8080/tcp": {
			{HostIP: "127.0.0.1", HostPort: "4000"},
			{HostIP: "::", HostPort: ""},
			{HostIP: "::", HostPort: "65536"},
		},
		"22/tcp": nil,
		"53/udp": {{HostIP: "0.0.0.0", HostPort: "5300"}},
	})
	want := []port{
		{Mapping{81, 80}, true},
		{Mapping{3000, 80}, true},
		{Mapping{4000, 8080}, true},
		{Mapping{9443, 443}, false},
	}
	if diff := cmp.Diff(want, got, cmp.AllowUnexported(port{})); diff != "" {
		t.Fatal(diff)
	}
	c := container{ports: got}
	for query, expected := range map[string][]port{
		"": want[:3], "web": want[:3], "3000": {{Mapping{3000, 80}, true}}, "9443": nil,
	} {
		if diff := cmp.Diff(expected, c.localPorts(query), cmp.AllowUnexported(port{})); diff != "" {
			t.Errorf("localPorts(%q) mismatch (-want +got)\n%s", query, diff)
		}
	}
}

func TestDockerQuery(t *testing.T) {
	c := container{
		name: "Backend-8080", service: "Shop/API", directory: "/tmp/checkout",
		ports: []port{{Mapping{3000, 8080}, true}},
	}
	for _, query := range []string{"", "hop", "api", "SHOP/api", "back", "end-80", "3000"} {
		if !c.matches(query) {
			t.Errorf("missing match for %q", query)
		}
	}
	for _, query := range []string{"300", "8080", "03000", "checkout", "missing", "999999999999999999999"} {
		if c.matches(query) {
			t.Errorf("unexpected match for %q", query)
		}
	}
}
