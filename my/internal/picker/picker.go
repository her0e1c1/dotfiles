package picker

import (
	"context"
	"errors"
	"io"
)

type Picker interface {
	One(ctx context.Context, rows []string, menu *Menu) (string, error)
	Many(ctx context.Context, rows []string, menu *Menu) ([]string, error)
	Index(ctx context.Context, rows []string, menu *Menu) (int, error)
	Indices(ctx context.Context, rows []string, menu *Menu) ([]int, error)
	Choose(ctx context.Context, rows []string, menu *Menu) (Result, error)
	Stream(ctx context.Context, input io.Reader, menu *Menu) (string, error)
	Walk(ctx context.Context, query string) ([]string, error)
	Input(ctx context.Context, prompt, text string, keys ...Key) (string, string, error)
}

type Result struct {
	Indices []int
	Key     string
}

var (
	ErrEmpty     = errors.New("no candidates")
	ErrNoHistory = errors.New("History is empty.")
)

func New() Picker { return &fzf{} }
