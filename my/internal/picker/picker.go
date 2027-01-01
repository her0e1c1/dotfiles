package picker

import (
	"context"
	"errors"
)

type Selector interface {
	Select(ctx context.Context, rows []string, multi bool) ([]int, string, error)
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

func One[T any](ctx context.Context, items Items[T], menu Selector) (T, error) {
	var zero T
	selected, _, err := Choose(ctx, items, menu, false)
	if err != nil {
		return zero, err
	}
	return selected[0], nil
}

func Many[T any](ctx context.Context, items Items[T], menu Selector) ([]T, error) {
	selected, _, err := Choose(ctx, items, menu, true)
	return selected, err
}

func Choose[T any](ctx context.Context, items Items[T], menu Selector, multi bool) ([]T, string, error) {
	if len(items.rows) != len(items.values) {
		return nil, "", ErrSelection
	}
	indices, key, err := menu.Select(ctx, items.rows, multi)
	if err != nil {
		return nil, "", err
	}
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
	return selected, key, nil
}

var (
	ErrEmpty     = errors.New("no candidates")
	ErrNoHistory = errors.New("History is empty.")
)
