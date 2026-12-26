package main

import (
	"os"
	"strings"
)

func navigate(_ string, words []string) error {
	dirs, err := existingPaths(os.Getenv("MYDIRS_HISTORY"), true)
	if err != nil {
		return err
	}
	files, err := existingPaths(os.Getenv("RECENT_FILES"), false)
	if err != nil {
		return err
	}
	var rows []string
	roots := make(map[string]bool)
	for _, root := range repositoryRoots(dirs) {
		roots[root] = true
		rows = append(rows, "[repo] "+root)
	}
	for _, dir := range dirs {
		if !roots[dir] {
			rows = append(rows, "[dir] "+dir)
		}
	}
	for _, file := range files {
		rows = append(rows, "[file] "+file)
	}
	if root, err := quietOutput("git", "rev-parse", "--show-toplevel"); err == nil {
		current, branches, err := recentBranches(root, true)
		if err != nil {
			return err
		}
		for _, name := range branches {
			if name != current {
				rows = append(rows, "[branch] "+name)
			}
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
