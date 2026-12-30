package watch

import "testing"

func TestWatchRefresh(t *testing.T) {
	var v view
	v.update([]row{{key: "a", text: "clean"}, {key: "b", text: "clean"}})
	v.move('j')
	v.update([]row{{key: "b", text: "dirty"}, {key: "a", text: "clean"}})
	if v.current != 0 || v.line(0, 0) != ">! dirty" || v.line(1, 0) != "   clean" {
		t.Fatal(v)
	}
	v.update([]row{{key: "a", text: "clean"}})
	if v.current != 0 || v.changed["a"] {
		t.Fatal(v)
	}
}

func TestWatchSection(t *testing.T) {
	var v view
	v.update([]row{{key: "PORTS\x001"}, {key: "PORTS\x002"}, {key: "DOCKER\x00api"}})
	v.move('\t')
	if v.rows[v.current].key != "DOCKER\x00api" {
		t.Fatal(v)
	}
	v.move('\t')
	if v.current != 0 {
		t.Fatal(v)
	}
}
