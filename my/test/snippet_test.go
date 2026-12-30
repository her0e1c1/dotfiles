package cli_test

import (
	"encoding/json"
	"maps"
	"slices"
	"testing"
)

const snippetPath = ".config/my/snippets.json"

type savedSnippets struct {
	Favorites map[string]struct {
		Line   string            `json:"line"`
		Values map[string]string `json:"values"`
	} `json:"favorites"`
	Commands map[string]struct {
		Recent  map[string][]string `json:"recent"`
		Sources map[string]string   `json:"sources"`
	} `json:"commands"`
}

func loadTestSnippets(t *testing.T) savedSnippets {
	t.Helper()
	var saved savedSnippets
	if err := json.Unmarshal([]byte(readFile(t, snippetPath)), &saved); err != nil {
		t.Fatal(err)
	}
	return saved
}

func TestSnippetReplay(t *testing.T) {
	setupCLI(t)
	writeFile(t, snippetPath, `{
		"favorites": {"show": {"line": "echo {env} {app} {tag}", "values": {"env":"stg", "app":"web api"}}},
		"commands": {"echo": {"sources": {"env":"dev|stg","app":"$(touch fetched | fzf)","tag":"$(cat {app})"}}}
	}`)
	writeFile(t, "web api", "v1; touch injected\n")
	checkEqual(t, runCLI(t, 0, "", "s", "show").out, "stg web api v1; touch injected\n")
	writeFile(t, "web api", "v2\n")
	checkEqual(t, runCLI(t, 0, "", "snippet", "show").out, "stg web api v2\n")
	book := loadTestSnippets(t)
	recent := book.Commands["echo"].Recent
	if !maps.Equal(book.Favorites["show"].Values, map[string]string{"env": "stg", "app": "web api"}) ||
		len(recent) != 2 ||
		!slices.Equal(recent["env"], []string{"stg"}) || !slices.Equal(recent["app"], []string{"web api"}) {
		t.Fatalf("unexpected saved values: %s", readFile(t, snippetPath))
	}
	checkAbsent(t, "fetched", "injected")
}

func TestSnippetSharedRules(t *testing.T) {
	setupCLI(t)
	writeFile(t, snippetPath, `{
		"favorites": {
			"api":{"line":"echo deploy {app}={tag}","values":{"app":"api"}},
			"web":{"line":"echo deploy --dry-run {app}={tag}","values":{"app":"web"}}
		},
		"commands":{"echo deploy":{"sources":{"tag":"$(cat {app})"}}}
	}`)
	writeFile(t, "api", "v1")
	writeFile(t, "web", "v2")
	for _, name := range []string{"api", "web", "api"} {
		want := "deploy api=v1\n"
		if name == "web" {
			want = "deploy --dry-run web=v2\n"
		}
		checkEqual(t, runCLI(t, 0, "", "s", name).out, want)
	}
	book := loadTestSnippets(t)
	if got := book.Commands["echo deploy"].Recent["app"]; !slices.Equal(got, []string{"api", "web"}) {
		t.Errorf("recent apps = %v", got)
	}

	before := readFile(t, snippetPath)
	checkContains(t, runCLI(t, 0, "\n", "s", "rm", "api").err, "api")
	checkEqual(t, readFile(t, snippetPath), before)
	runCLI(t, 0, "y\n", "s", "rm", "api")
	checkContains(t, runCLI(t, 1, "", "s", "api").err, "unknown snippet")
	remaining := loadTestSnippets(t)
	if len(remaining.Favorites) != 1 ||
		!maps.Equal(remaining.Favorites["web"].Values, book.Favorites["web"].Values) {
		t.Fatalf("removal changed unrelated favorites: %s", readFile(t, snippetPath))
	}
	checkEqual(t, remaining.Commands["echo deploy"].Sources["tag"], "$(cat {app})")
}

func TestSnippetFailedSource(t *testing.T) {
	setupCLI(t)
	for _, tc := range []struct {
		sources, want string
	}{
		{`{"tag":"$(false | cat)"}`, "tag"},
		{`{"tag":"$(touch fetched; echo {other})","other":"$(echo {tag})"}`, "circular reference"},
	} {
		before := `{"favorites":{"run":{"line":"echo {app} {tag} >ran","values":{"app":"api"}}},
				"commands":{"echo":{"sources":` + tc.sources + `}}}`
		writeFile(t, snippetPath, before)
		checkContains(t, runCLI(t, 1, "", "s", "run").err, tc.want)
		checkEqual(t, readFile(t, snippetPath), before)
		checkAbsent(t, "ran", "fetched")
	}
}
