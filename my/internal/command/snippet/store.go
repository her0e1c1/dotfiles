package snippet

import (
	"encoding/json"
	"errors"
	"fmt"
	"maps"
	"os"
	"path/filepath"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/filesystem"
	"github.com/her0e1c1/dotfiles/my/internal/core/lines"
)

type snippet struct {
	Line         string            `json:"line"`
	Values       map[string]string `json:"values"`
	Fingerprints map[string]string `json:"fingerprints,omitempty"`
}

type rules struct {
	Template string              `json:"template"`
	Sources  map[string]string   `json:"sources"`
	Recent   map[string][]string `json:"recent"`
}

type book struct {
	Favorites map[string]snippet `json:"favorites"`
	Commands  map[string]*rules  `json:"commands"`
	original  []byte
}

func readBook() (*book, error) {
	data, err := os.ReadFile(filesystem.InHome(".config/my/snippets.json"))
	if err != nil && !errors.Is(err, os.ErrNotExist) {
		return nil, err
	}
	book := &book{}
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
		book.Commands = make(map[string]*rules)
	}
	return book, nil
}

func (b *book) write() error {
	path := filesystem.InHome(".config/my/snippets.json")
	if err := os.MkdirAll(filepath.Dir(path), 0o700); err != nil {
		return err
	}
	maps.DeleteFunc(b.Commands, func(_ string, r *rules) bool {
		return r == nil || (r.Template == "" && len(r.Sources) == 0 && len(r.Recent) == 0)
	})
	data, err := json.MarshalIndent(b, "", "  ")
	if err != nil {
		return err
	}
	return filesystem.WithLock(path, func() error {
		if b.original == nil && filesystem.RegularFile(path) {
			return errors.New("snippets changed, please reopen the editor")
		}
		return filesystem.ReplaceFile(path, string(data)+"\n", b.original, 0o600)
	})
}

func commandScope(line string) string {
	var prefix []string
	for _, word := range splitWords(line) {
		if key, _, ok := strings.Cut(word, "="); len(prefix) == 0 && ok && argumentName.MatchString(key) {
			continue
		}
		if strings.HasPrefix(word, "-") || strings.ContainsAny(word, "{}=$'\"|;&") {
			break
		}
		prefix = append(prefix, word)
	}
	return strings.Join(prefix, " ")
}

func (b *book) rules(line string) *rules {
	scope := commandScope(line)
	r := b.Commands[scope]
	if r == nil {
		r = &rules{}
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

func (b *book) favorite(name string) (snippet, error) {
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

func (b *book) names() []string {
	return slices.Sorted(maps.Keys(b.Favorites))
}

func (s *snippet) saved(fields []fieldSpec) snippet {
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

func remember(s snippet, fields []fieldSpec) error {
	if len(fields) == 0 {
		return nil
	}
	book, err := readBook()
	if err != nil {
		return err
	}
	rules := book.rules(s.Line)
	changed := false
	for _, f := range fields {
		if !f.dynamic() && s.Values[f.name] != "" {
			values := rules.Recent[f.name]
			if len(values) == 0 || values[0] != s.Values[f.name] {
				rules.Recent[f.name] = lines.Unique(append([]string{s.Values[f.name]}, values...))
				changed = true
			}
		}
	}
	if changed {
		return book.write()
	}
	return nil
}
