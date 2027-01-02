package fzf

import (
	"slices"
	"strings"

	"github.com/samber/lo"
)

type Menu struct {
	Prompt, Query, Enter, Caption, Copy            string
	Keys                                           []Key
	Multi                                          bool
	Preview                                        Preview
	AutoSelect, ExitOnEmpty, KeepOrder, FullScreen bool
	mode                                           mode
}

type KeyName string

type Key struct {
	name  KeyName
	label string
}

func Bind(name KeyName, label string) Key {
	return Key{name: name, label: label}
}

func (k Key) help() string {
	parts := lo.Map(strings.Split(string(k.name), "-"), func(part string, _ int) string {
		return strings.ToUpper(part[:1]) + part[1:]
	})
	return strings.Join(parts, "-") + ": " + k.label
}

func help(multi bool, enter string, keys []Key, width int) string {
	var parts []string
	if multi {
		parts = append(parts, "Tab: select multiple")
	}
	parts = append(parts, "Enter: "+enter)
	parts = append(parts, lo.Map(keys, func(key Key, _ int) string { return key.help() })...)
	const gap = "   "
	var text strings.Builder
	line := 0
	for i, part := range parts {
		switch {
		case i == 0:
		case width > 0 && line+len(gap)+len(part) > width:
			text.WriteString("\n")
			line = 0
		default:
			text.WriteString(gap)
			line += len(gap)
		}
		text.WriteString(part)
		line += len(part)
	}
	return text.String()
}

func (m *Menu) expected() []Key {
	keys := m.Keys
	if m.Copy != "" {
		keys = append(slices.Clip(keys), Bind(CopyKey, "copy "+m.Copy))
	}
	return keys
}

func (m *Menu) header(multi bool, width int) string {
	keys := m.expected()
	if m.Preview.label != "" {
		keys = append([]Key{Bind(previewKey, m.Preview.label)}, keys...)
	}
	text := help(multi, m.Enter, keys, width)
	if m.Caption != "" {
		text += "\n" + m.Caption
	}
	return text
}

func expect(keys []Key) []string {
	if len(keys) == 0 {
		return nil
	}
	names := lo.Map(keys, func(key Key, _ int) string { return string(key.name) })
	return []string{"--expect", strings.Join(names, ",")}
}

type mode int

const (
	plain mode = iota
	history
	paths
	records
	pairs
)

func Plain(prompt, enter string) *Menu {
	m := new(Menu)
	m.Prompt, m.Enter = prompt, enter
	return m
}

func Auto(prompt, enter string) *Menu {
	m := Plain(prompt, enter)
	m.AutoSelect, m.ExitOnEmpty = true, true
	return m
}

func History(prompt, enter string, words []string) *Menu {
	m := Plain(prompt, enter)
	m.mode, m.Query = history, strings.Join(words, " ")
	return m
}

func Records(prompt, enter string) *Menu {
	m := Plain(prompt, enter)
	m.mode = records
	return m
}

func Paths(prompt, enter string, words []string) *Menu {
	m := Plain(prompt, enter)
	m.mode, m.Query = paths, strings.Join(words, " ")
	return m
}

func NULPairs(prompt, enter string) *Menu {
	m := Plain(prompt, enter)
	m.mode = pairs
	return m
}
