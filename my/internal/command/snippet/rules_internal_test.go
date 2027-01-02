package snippet

import (
	"maps"
	"os"
	"slices"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/filesystem"
)

func TestSnippetParentChange(t *testing.T) {
	s := snippet{
		Line:   "kubectl logs {container} --tail={tail}",
		Values: map[string]string{"context": "west", "ns": "dev", "pod": "api", "container": "web", "tail": "50"},
	}
	fields, err := planFields(s.Line, map[string]string{
		"ns":        "$(namespaces {context} | fzf)",
		"pod":       "$(pods {context} {ns} | fzf)",
		"container": "$(containers {pod} | fzf)",
	})
	if err != nil {
		t.Fatal(err)
	}
	names := make([]string, 0, len(fields))
	for _, f := range fields {
		names = append(names, f.name)
	}
	if !slices.Equal(names, []string{"context", "ns", "pod", "container", "tail"}) {
		t.Fatal(names)
	}
	before := maps.Clone(s.Values)
	s.change(fields, "ns", "dev")
	if !maps.Equal(before, s.Values) {
		t.Fatal("selecting the same parent cleared a value")
	}
	s.change(fields, "ns", "prod")
	if !maps.Equal(s.Values, map[string]string{"context": "west", "ns": "prod", "tail": "50"}) {
		t.Fatal(s.Values)
	}
}

func TestSnippetPipelines(t *testing.T) {
	fields, err := planFields("show {id} {label}", map[string]string{
		"id":    "$(printf '%s\\n' one two | cat |fzf)",
		"label": "$(printf '%s' 'input | fzf')",
	})
	if err != nil {
		t.Fatal(err)
	}
	options, err := fields[0].choices(t.Context(), nil)
	if err != nil || !slices.Equal(options, []string{"one", "two"}) {
		t.Fatalf("choices %v: %v", options, err)
	}
	got := fields[0].options("stale", []string{"two", "old"}, options)
	if !slices.Equal(got, []string{"two", "one"}) {
		t.Fatal(got)
	}
	if !fields[1].dynamic() {
		t.Fatal("literal pipe was interpreted as a picker")
	}
}

func TestSnippetScopes(t *testing.T) {
	for line, want := range map[string]string{
		"GCP_TARGET=dev gcp trigger run {name}":    "gcp trigger run",
		"kubectl logs -n {namespace} {pod}":        "kubectl logs",
		"kubectl get pods --namespace={namespace}": "kubectl get pods",
	} {
		if got := commandScope(line); got != want {
			t.Errorf("%s got %q, want %q", line, got, want)
		}
	}
}

func loadTestSnippets(t *testing.T) *book {
	t.Helper()
	book, err := readBook()
	if err != nil {
		t.Fatal(err)
	}
	return book
}

func TestSnippetConcurrentSaves(t *testing.T) {
	t.Setenv("HOME", t.TempDir())
	for _, name := range []string{"first", "second"} {
		current, stale := loadTestSnippets(t), loadTestSnippets(t)
		current.Favorites[name] = snippet{Line: "echo saved"}
		if err := current.write(); err != nil {
			t.Fatal(err)
		}
		if err := stale.write(); err == nil {
			t.Fatalf("overwrote %s save", name)
		}
	}
	info, err := os.Stat(filesystem.InHome(".config/my/snippets.json"))
	if err != nil || info.Mode().Perm() != 0o600 {
		t.Fatalf("permissions: %v, %v", info, err)
	}
}
