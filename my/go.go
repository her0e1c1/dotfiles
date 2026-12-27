package main

import (
	"slices"
	"strings"

	"github.com/spf13/cobra"
)

func navigate(_ *cobra.Command, words []string) error {
	settings, err := loadSettings()
	if err != nil {
		return err
	}
	dirs, err := existingPaths(settings.DirectoryHistory, true)
	if err != nil {
		return err
	}
	var roots []string
	if slices.Contains(settings.GoKinds, "repo") {
		roots = repositoryRoots(dirs)
	}
	var rows []string
	for _, kind := range settings.GoKinds {
		var values []string
		switch kind {
		case "repo":
			values = withoutCurrent(roots)
		case "dir":
			values = withoutCurrent(slices.DeleteFunc(dirs, func(dir string) bool { return slices.Contains(roots, dir) }))
		case "file":
			values, err = existingPaths(settings.FileHistory, false)
		case "branch":
			values, err = otherBranches()
		}
		if err != nil {
			return err
		}
		for _, value := range values {
			rows = append(rows, "["+kind+"] "+value)
		}
	}
	selected, err := pick(rows, "go", words)
	if err != nil {
		return err
	}
	tag, value, _ := strings.Cut(selected[0], " ")
	switch tag {
	case "[file]":
		return shellAction("open_file", value)
	case "[branch]":
		return switchBranch(value)
	default:
		return shellAction("cdls", value)
	}
}

func otherBranches() ([]string, error) {
	if root, err := quietOutput("git", "rev-parse", "--show-toplevel"); err == nil {
		current, branches, err := recentBranches(root, true)
		return slices.DeleteFunc(branches, func(name string) bool { return name == current }), err
	}
	return nil, nil
}
