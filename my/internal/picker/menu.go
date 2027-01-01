package picker

import "strings"

type Menu struct {
	Prompt, Query, Header                          string
	Keys                                           []string
	Preview                                        Preview
	AutoSelect, ExitOnEmpty, KeepOrder, FullScreen bool
	mode                                           mode
}

type mode int

const (
	plain mode = iota
	history
	paths
	records
)

func New(prompt string) *Menu {
	m := new(Menu)
	m.Prompt = prompt
	return m
}

func Auto(prompt string) *Menu {
	m := New(prompt)
	m.AutoSelect, m.ExitOnEmpty = true, true
	return m
}

func History(prompt string, words []string) *Menu {
	m := New(prompt)
	m.mode, m.Query = history, strings.Join(words, " ")
	return m
}

func Records(prompt string) *Menu {
	m := New(prompt)
	m.mode = records
	return m
}

func Paths(prompt string, words []string) *Menu {
	m := New(prompt)
	m.mode, m.Query = paths, strings.Join(words, " ")
	return m
}
