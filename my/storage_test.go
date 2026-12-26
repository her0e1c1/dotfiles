package main

import (
	"os"
	"path/filepath"
	"reflect"
	"testing"
)

func TestRecords(t *testing.T) {
	tests := []struct {
		name, data        string
		commands, editing bool
		want              []record
	}{
		{"empty", "", true, true, nil},
		{"plain commands", "ls\ngit status", true, true, []record{{"ls", "ls\n"}, {"git status", "git status"}}},
		{"empty line", "ls\n\n", true, false, []record{{"ls", "ls\n"}, {"", "\n"}}},
		{
			"multiline command", "#1\nfirst\nsecond\n#2\nls\n", true, true,
			[]record{{"first\nsecond", "#1\nfirst\nsecond\n"}, {"ls", "#2\nls\n"}},
		},
		{"plain before timestamps", "ls\n#1\npwd\n", true, false, []record{{"ls", "ls\n"}, {"pwd", "#1\npwd\n"}}},
		{"path that looks like a timestamp", "#1\n/a\n", false, true, []record{{"#1", "#1\n"}, {"/a", "/a\n"}}},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			got, err := records(test.data, test.commands, test.editing)
			if err != nil || !reflect.DeepEqual(got, test.want) {
				t.Errorf("records() = %q, %v, want %q", got, err, test.want)
			}
		})
	}
	if _, err := records("ls\n#1\npwd\n", true, true); err == nil {
		t.Error("records() edits mixed timestamp formats")
	}
}

func TestTrimCommand(t *testing.T) {
	for command, want := range map[string]string{
		"ls":                "ls",
		" ls -l \t ":        " ls -l",
		" \t":               "",
		`echo a\   `:        `echo a\ `,
		`echo a\\  `:        `echo a\\`,
		`echo a\\\` + "\t ": `echo a\\\` + "\t",
		`echo a\`:           `echo a\`,
	} {
		if got := trimCommand(command); got != want {
			t.Errorf("trimCommand(%q) = %q, want %q", command, got, want)
		}
	}
}

func TestCleanCommands(t *testing.T) {
	for data, want := range map[string]string{
		"ls\npwd\nls \n":            "pwd\nls\n",
		"ls\n\n\nls":                "\n\nls",
		"#1\nls\n#2\npwd\n#3\nls\n": "#2\npwd\n#3\nls\n",
		"#1\na \nb \n":              "#1\na \nb\n",
	} {
		path := filepath.Join(t.TempDir(), "history")
		if err := os.WriteFile(path, []byte(data), 0600); err != nil {
			t.Fatal(err)
		}
		entries, err := records(data, true, true)
		if err != nil {
			t.Fatal(err)
		}
		if err := cleanCommands(path, []byte(data), entries); err != nil {
			t.Fatal(err)
		}
		if got, _ := os.ReadFile(path); string(got) != want {
			t.Errorf("cleanCommands(%q) wrote %q, want %q", data, got, want)
		}
	}
}
