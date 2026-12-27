package main

import (
	"testing"

	"github.com/google/go-cmp/cmp"
)

func TestDockerContainers(t *testing.T) {
	const data = `{"id":"c","name":"/web-2","state":"running","project":"store","service":"web",` +
		`"directory":"/src/My Project","ports":{"80/tcp":[{"HostIp":"127.0.0.1","HostPort":"3000"}]}}
{"id":"a","name":"/cache","state":"running","project":null,"ports":null}
{"id":"d","name":"/worker","state":"exited"}
{"id":"e","name":"/queue","state":"running","project":"jobs","service":"web\nworker"}
{"id":"b","name":"/web-1","state":"running","project":"store","service":"web","directory":"/src/My Project"}`
	got, err := parseDockerContainers(data)
	if err != nil {
		t.Fatal(err)
	}
	want := []dockerContainer{
		{id: "a", name: "cache"},
		{id: "e", name: "queue", service: "jobs/web worker"},
		{id: "b", name: "web-1", service: "store/web", directory: "/src/My Project"},
		{
			id: "c", name: "web-2", service: "store/web", directory: "/src/My Project",
			ports: []dockerPort{{"3000", "80", true}},
		},
	}
	if diff := cmp.Diff(want, got, cmp.AllowUnexported(dockerContainer{}, dockerPort{})); diff != "" {
		t.Fatal(diff)
	}
	if _, err := parseDockerContainers(data + "\n{"); err == nil {
		t.Fatal("accepted incomplete Docker output")
	}
}

func TestDockerPublishedPorts(t *testing.T) {
	got := publishedPorts(map[string][]dockerBinding{
		"80/tcp":   {{"0.0.0.0", "3000"}, {"::", "3000"}, {"::1", "81"}},
		"443/tcp":  {{"192.0.2.1", "9443"}},
		"8080/tcp": {{"127.0.0.1", "4000"}, {"::", ""}, {"::", "65536"}},
		"22/tcp":   nil,
		"53/udp":   {{"0.0.0.0", "5300"}},
	})
	want := []dockerPort{{"81", "80", true}, {"3000", "80", true}, {"4000", "8080", true}, {"9443", "443", false}}
	if diff := cmp.Diff(want, got, cmp.AllowUnexported(dockerPort{})); diff != "" {
		t.Fatal(diff)
	}
	c := dockerContainer{ports: got}
	for query, expected := range map[string][]dockerPort{
		"": want[:3], "web": want[:3], "3000": {{"3000", "80", true}}, "9443": nil,
	} {
		if diff := cmp.Diff(expected, c.localPorts(query), cmp.AllowUnexported(dockerPort{})); diff != "" {
			t.Errorf("localPorts(%q) mismatch (-want +got)\n%s", query, diff)
		}
	}
}

func TestDockerQuery(t *testing.T) {
	c := dockerContainer{
		name: "Backend-8080", service: "Shop/API", directory: "/tmp/checkout",
		ports: []dockerPort{{"3000", "8080", true}},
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
