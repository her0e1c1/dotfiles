package main

import (
	"context"
	"slices"
	"strings"

	"github.com/spf13/cobra"
)

const branchKind = "branch"

func goCommand() *cobra.Command {
	return &cobra.Command{
		Use:     "go [--] [query]",
		Aliases: []string{"g"},
		Short:   "Pick a recent repository, directory, file or branch and go there",
		RunE:    navigate,
	}
}

func navigate(cmd *cobra.Command, words []string) error {
	ctx := cmd.Context()
	settings, err := loadSettings()
	if err != nil {
		return err
	}
	dirs, err := existingPaths(settings.DirectoryHistory, true)
	if err != nil {
		return err
	}
	rows, err := navigationRows(ctx, settings.GoKinds, dirs, settings.FileHistory)
	if err != nil {
		return err
	}
	selected, err := pick(ctx, rows, "go", words)
	if err != nil {
		return err
	}
	tag, value, _ := strings.Cut(selected[0], " ")
	switch tag {
	case "[file]":
		return openFile(ctx, value, "")
	case "[" + branchKind + "]":
		return switchBranch(ctx, value)
	default:
		return changeDirectory(value, true)
	}
}

func navigationRows(ctx context.Context, kinds, dirs []string, fileHistory string) ([]string, error) {
	var roots []string
	var err error
	if slices.Contains(kinds, "repo") {
		roots, err = repositoryRoots(ctx, dirs, true)
		if err != nil {
			return nil, err
		}
	}
	var rows []string
	for _, kind := range kinds {
		var values []string
		switch kind {
		case "repo":
			values = withoutCurrent(roots)
		case "dir":
			values = withoutCurrent(slices.DeleteFunc(dirs, func(dir string) bool { return slices.Contains(roots, dir) }))
		case "file":
			values, err = existingPaths(fileHistory, false)
		case branchKind:
			values, err = otherBranches(ctx)
		}
		if err != nil {
			return nil, err
		}
		for _, value := range values {
			rows = append(rows, "["+kind+"] "+value)
		}
	}
	return rows, nil
}

func otherBranches(ctx context.Context) ([]string, error) {
	if root, err := quietOutput(ctx, "git", "rev-parse", "--show-toplevel"); err == nil {
		current, branches, err := recentBranches(ctx, root, true)
		return slices.DeleteFunc(branches, func(name string) bool { return name == current }), err
	}
	return nil, nil
}
