package main

import (
	"encoding/json"
	"errors"
	"fmt"
	"maps"
	"os"
	"path/filepath"
	"slices"
	"strings"
)

type snippet struct {
	Line         string            `json:"line"`
	Values       map[string]string `json:"values"`
	Fingerprints map[string]string `json:"fingerprints,omitempty"`
}

type snippetRules struct {
	Template string              `json:"template"`
	Sources  map[string]string   `json:"sources"`
	Recent   map[string][]string `json:"recent"`
}

type snippetBook struct {
	Favorites map[string]snippet       `json:"favorites"`
	Commands  map[string]*snippetRules `json:"commands"`
	original  []byte
}

func readSnippets() (*snippetBook, error) {
	data, err := os.ReadFile(inHome(".config/my/snippets.json"))
	if err != nil && !errors.Is(err, os.ErrNotExist) {
		return nil, err
	}
	book := &snippetBook{}
	if err == nil {
		if err = json.Unmarshal(data, book); err != nil {
			return nil, fmt.Errorf("snippets.json: %w", err)
		}
	}
	book.original = data
	if book.Favorites == nil {
		book.Favorites = make(map[string]snippet)
	}
	if book.Commands == nil {
		book.Commands = make(map[string]*snippetRules)
	}
	return book, nil
}

func (b *snippetBook) write() error {
	path := inHome(".config/my/snippets.json")
	if err := os.MkdirAll(filepath.Dir(path), 0o700); err != nil {
		return err
	}
	maps.DeleteFunc(b.Commands, func(_ string, r *snippetRules) bool {
		return r == nil || (r.Template == "" && len(r.Sources) == 0 && len(r.Recent) == 0)
	})
	data, err := json.MarshalIndent(b, "", "  ")
	if err != nil {
		return err
	}
	return withHistoryLock(path, func() error {
		if b.original == nil && regularFile(path) {
			return errors.New("snippets changed, please reopen the editor")
		}
		return replaceFile(path, string(data)+"\n", b.original, 0o600)
	})
}

func snippetScope(line string) string {
	var prefix []string
	for _, word := range snippetWords(line) {
		if key, _, ok := strings.Cut(word, "="); len(prefix) == 0 && ok && snippetArgumentName.MatchString(key) {
			continue
		}
		if strings.HasPrefix(word, "-") || strings.ContainsAny(word, "{}=$'\"|;&") {
			break
		}
		prefix = append(prefix, word)
	}
	return strings.Join(prefix, " ")
}

func (b *snippetBook) rules(line string) *snippetRules {
	scope := snippetScope(line)
	r := b.Commands[scope]
	if r == nil {
		r = &snippetRules{}
		b.Commands[scope] = r
	}
	if r.Sources == nil {
		r.Sources = make(map[string]string)
	}
	if r.Recent == nil {
		r.Recent = make(map[string][]string)
	}
	return r
}

func (b *snippetBook) favorite(name string) (snippet, error) {
	s, ok := b.Favorites[name]
	if !ok {
		return snippet{}, fmt.Errorf("unknown snippet %q", name)
	}
	s.Values = maps.Clone(s.Values)
	s.Fingerprints = maps.Clone(s.Fingerprints)
	if s.Values == nil {
		s.Values = make(map[string]string)
	}
	return s, nil
}

func (b *snippetBook) names() []string {
	return slices.Sorted(maps.Keys(b.Favorites))
}

func (s *snippet) saved(fields []snippetField) snippet {
	saved := snippet{Line: s.Line, Values: make(map[string]string), Fingerprints: make(map[string]string)}
	for _, f := range fields {
		if f.dynamic() {
			continue
		}
		saved.Values[f.name] = s.Values[f.name]
		if hash := s.Fingerprints[f.name]; hash != "" {
			saved.Fingerprints[f.name] = hash
		}
	}
	return saved
}

func rememberSnippet(s snippet, fields []snippetField) error {
	if len(fields) == 0 {
		return nil
	}
	book, err := readSnippets()
	if err != nil {
		return err
	}
	rules := book.rules(s.Line)
	changed := false
	for _, f := range fields {
		if !f.dynamic() && s.Values[f.name] != "" {
			values := rules.Recent[f.name]
			if len(values) == 0 || values[0] != s.Values[f.name] {
				rules.Recent[f.name] = unique(append([]string{s.Values[f.name]}, values...))
				changed = true
			}
		}
	}
	if changed {
		return book.write()
	}
	return nil
}
