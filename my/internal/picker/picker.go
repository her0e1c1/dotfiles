package picker

import (
	"context"
	"errors"
	"io"
)

type Single interface {
	One(ctx context.Context, rows []string, menu *Menu) (string, error)
}

type Strings interface {
	Single
	Many(ctx context.Context, rows []string, menu *Menu) ([]string, error)
}

type Walker interface {
	Walk(ctx context.Context, query string) ([]string, error)
}

type Streamer interface {
	Stream(ctx context.Context, input io.Reader, menu *Menu) (string, error)
}

type Chooser interface {
	Choose(ctx context.Context, rows []string, menu *Menu) (Result, error)
}

type Picker interface {
	Strings
	Walker
	Streamer
	Chooser
	Index(ctx context.Context, rows []string, menu *Menu) (int, error)
	Indices(ctx context.Context, rows []string, menu *Menu) ([]int, error)
	Input(ctx context.Context, prompt, text, hint string) (string, bool, error)
}

type Result struct {
	Indices []int
	Key     string
}

var (
	ErrEmpty     = errors.New("no candidates")
	ErrNoHistory = errors.New("History is empty.")
)

func (p *FZF) One(ctx context.Context, rows []string, menu *Menu) (string, error) {
	index, err := p.Index(ctx, rows, menu)
	if err != nil {
		return "", err
	}
	return rows[index], nil
}

func (p *FZF) Many(ctx context.Context, rows []string, menu *Menu) ([]string, error) {
	indices, err := p.Indices(ctx, rows, menu)
	if err != nil {
		return nil, err
	}
	selected := make([]string, len(indices))
	for i, index := range indices {
		selected[i] = rows[index]
	}
	return selected, nil
}

func (*FZF) Index(ctx context.Context, rows []string, menu *Menu) (int, error) {
	result, err := choose(ctx, rows, menu, false)
	if err != nil {
		return -1, err
	}
	return result.Indices[0], nil
}

func (*FZF) Indices(ctx context.Context, rows []string, menu *Menu) ([]int, error) {
	result, err := choose(ctx, rows, menu, true)
	return result.Indices, err
}

func (*FZF) Choose(ctx context.Context, rows []string, menu *Menu) (Result, error) {
	return choose(ctx, rows, menu, menu.Multi)
}
