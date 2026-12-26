package main

import (
	"slices"
	"strings"
	"testing"
)

func TestChoices(t *testing.T) {
	const paths = "edit list copy delete clean"
	for before, want := range map[string]string{
		"":                    "bh branch_history ch command_history dh directory_history doctor env fh file_history go ip port pt replace repository_history rh",
		"ch":                  paths,
		"command_history":     paths,
		"dh":                  paths + " cd",
		"fh":                  paths + " open",
		"rh":                  "list cd copy",
		"bh":                  "list copy switch",
		"port":                "list kill find open info cd pick",
		"ip":                  "local global",
		"go":                  "",
		"replace":             "-y --yes --dry-run -h --help",
		"replace *.go s/a/b/": "-y --yes --dry-run -h --help",
		"replace -y *.go":     "-h --help",
		"replace *.go --yes":  "-h --help",
		"replace --dry-run":   "-h --help",
		"replace --help":      "",
		"replace -y -- *.go":  "",
		"env":                 "",
		"doctor":              "",
		"other":               "",
		"ch list":             "",
		"ch list git":         "--delete",
		"ch list -- git":      "",
		"ch list a --delete":  "",
		`ch list ""`:          "",
		"ch copy git":         "",
		"fh list notes":       "--delete",
		"dh list":             "--repo",
		"dh list work":        "--delete",
		"dh list --repo work": "",
		"dh copy":             "",
		"rh list work":        "",
		"bh list":             "--all",
		"bh copy":             "--all",
		"bh switch":           "",
		"bh list --all":       "",
		"pt pick":             "info open cd",
		"pt pick cd":          "",
		"pt kill":             "",
		"ip local":            "",
		"other list git":      "",
	} {
		if got := choices(strings.Fields(before)); !slices.Equal(got, strings.Fields(want)) {
			t.Errorf("choices(%q) = %q, want %q", before, got, want)
		}
	}
}
