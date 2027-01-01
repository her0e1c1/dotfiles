package picker

import (
	"context"
	"errors"
)

type Picker interface {
	Select(ctx context.Context, req Request) (Selection, error)
}

type Request struct {
	Rows  []string
	Menu  *Menu
	Multi bool
}

type Selection struct {
	Indices []int
	Key     string
}

type Items[T any] struct {
	rows   []string
	values []T
}

func Rows[T any](rows []string, values []T) Items[T] {
	return Items[T]{rows: rows, values: values}
}

func Strings(rows []string) Items[string] {
	return Rows(rows, rows)
}

func Indexed(rows []string) Items[int] {
	indices := make([]int, len(rows))
	for i := range rows {
		indices[i] = i
	}
	return Rows(rows, indices)
}

func One[T any](ctx context.Context, pick Picker, items Items[T], menu *Menu) (T, error) {
	var zero T
	selected, _, err := Choose(ctx, pick, items, menu, false)
	if err != nil {
		return zero, err
	}
	return selected[0], nil
}

func Many[T any](ctx context.Context, pick Picker, items Items[T], menu *Menu) ([]T, error) {
	selected, _, err := Choose(ctx, pick, items, menu, true)
	return selected, err
}

func Choose[T any](ctx context.Context, pick Picker, items Items[T], menu *Menu, multi bool) ([]T, string, error) {
	if len(items.rows) != len(items.values) {
		return nil, "", ErrSelection
	}
	selection, err := pick.Select(ctx, Request{Rows: items.rows, Menu: menu, Multi: multi})
	if err != nil {
		return nil, "", err
	}
	indices := selection.Indices
	if len(indices) == 0 || (!multi && len(indices) != 1) {
		return nil, "", ErrSelection
	}
	selected := make([]T, len(indices))
	for i, index := range indices {
		if index < 0 || index >= len(items.values) {
			return nil, "", ErrSelection
		}
		selected[i] = items.values[index]
	}
	return selected, selection.Key, nil
}

var (
	ErrEmpty     = errors.New("no candidates")
	ErrNoHistory = errors.New("History is empty.")
)
