package picker

import "strings"

type Menu struct {
	Prompt, Query, Header                          string
	Keys                                           []string
	Multi                                          bool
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
	pairs
)

func Plain(prompt string) *Menu {
	m := new(Menu)
	m.Prompt = prompt
	return m
}

func Auto(prompt string) *Menu {
	m := Plain(prompt)
	m.AutoSelect, m.ExitOnEmpty = true, true
	return m
}

func History(prompt string, words []string) *Menu {
	m := Plain(prompt)
	m.mode, m.Query = history, strings.Join(words, " ")
	return m
}

func Records(prompt string) *Menu {
	m := Plain(prompt)
	m.mode = records
	return m
}

func Paths(prompt string, words []string) *Menu {
	m := Plain(prompt)
	m.mode, m.Query = paths, strings.Join(words, " ")
	return m
}

func NULPairs(prompt string) *Menu {
	m := Plain(prompt)
	m.mode = pairs
	return m
}
