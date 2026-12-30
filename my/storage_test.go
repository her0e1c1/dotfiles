package main

import (
	"io"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"github.com/google/go-cmp/cmp"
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
			if err != nil {
				t.Fatal(err)
			}
			if diff := cmp.Diff(test.want, got, cmp.AllowUnexported(record{})); diff != "" {
				t.Errorf("records() (-want +got):\n%s", diff)
			}
		})
	}
	if _, err := records("ls\n#1\npwd\n", true, true); err == nil {
		t.Error("records() edits mixed timestamp formats")
	}
}

func FuzzRecords(f *testing.F) {
	f.Add("", true)
	f.Add("ls\n\n#1\npwd", true)
	f.Add("#1\nfirst\nsecond\n#2\n#3\n\xff\n", true)
	f.Add("#1\n/dir with spaces\n", false)
	f.Fuzz(func(t *testing.T, data string, commands bool) {
		entries, err := records(data, commands, false)
		if err != nil {
			t.Fatal(err)
		}
		var rebuilt strings.Builder
		for _, entry := range entries {
			if entry.raw == "" || !strings.HasSuffix(strings.TrimSuffix(entry.raw, "\n"), entry.key) {
				t.Fatalf("invalid history record %q", entry)
			}
			rebuilt.WriteString(entry.raw)
		}
		if rebuilt.String() != data {
			t.Fatalf("reassembled history = %q, want %q", rebuilt.String(), data)
		}
	})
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

func TestTimestampedCommand(t *testing.T) {
	for entry, want := range map[record]string{
		{"echo old  ", "echo old  \n"}:       "#0\necho old  \n",
		{"ls", "ls"}:                         "#0\nls\n",
		{"", "\n"}:                           "#0\n\n",
		{"ls", "#0\nls\n"}:                   "#0\nls\n",
		{"first\nlast", "#7\nfirst\nlast"}:   "#7\nfirst\nlast\n",
		{"first\nlast", "#7\nfirst\nlast\n"}: "#7\nfirst\nlast\n",
	} {
		if got := entry.timestamped(); got != want {
			t.Errorf("timestamped(%q) = %q, want %q", entry, got, want)
		}
	}
}

func TestCleanCommands(t *testing.T) {
	for data, want := range map[string]string{
		"echo a\\   \necho b\\\\  \necho a\n":                                 "echo a\\ \necho b\\\\\necho a\n",
		"#1\necho one \necho two\n#2\necho two\n#3\necho one \necho two \t\n": "#2\necho two\n#3\necho one \necho two\n",
		"ls\ncd\nls \n":            "cd\nls\n",
		"ls -l\n\n\nls -l":         "\n\nls -l",
		"#1\nls\n#2\ncd\n#3\nls\n": "#2\ncd\n#3\nls\n",
		"#1\na \nb \n":             "#1\na \nb\n",
	} {
		path := filepath.Join(t.TempDir(), "history")
		if err := os.WriteFile(path, []byte(data), 0o600); err != nil {
			t.Fatal(err)
		}
		entries, err := records(data, true, true)
		if err != nil {
			t.Fatal(err)
		}
		if err := cleanCommands(path, []byte(data), entries, false); err != nil {
			t.Fatal(err)
		}
		if got, err := os.ReadFile(path); err != nil || string(got) != want {
			t.Errorf("cleanCommands(%q) wrote %q, %v, want %q", data, got, err, want)
		}
	}
}

func TestRewriteKeepsLinesAppendedToTheReplacedFile(t *testing.T) {
	path := filepath.Join(t.TempDir(), "history")
	if err := os.WriteFile(path, []byte("ls\ncd\nls\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	replaced := openForTest(t, path, os.O_RDONLY)
	writer := openForTest(t, path, os.O_WRONLY|os.O_APPEND)
	if _, err := io.ReadAll(replaced); err != nil {
		t.Fatal(err)
	}
	if err := replaceFile(path, "cd\nls\n", nil, 0o600); err != nil {
		t.Fatal(err)
	}
	if _, err := writer.WriteString("echo late\n"); err != nil {
		t.Fatal(err)
	}
	if err := appendLateWrites(path, replaced); err != nil {
		t.Fatal(err)
	}
	if got, err := os.ReadFile(path); err != nil || string(got) != "cd\nls\necho late\n" {
		t.Errorf("history = %q, %v, want the late line after the rewrite", got, err)
	}
}

func openForTest(t *testing.T, path string, flag int) *os.File {
	t.Helper()
	file, err := os.OpenFile(filepath.Clean(path), flag, 0)
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() {
		if err := file.Close(); err != nil {
			t.Error(err)
		}
	})
	return file
}

func TestReplaceFileCleansUpAfterConcurrentEdit(t *testing.T) {
	dir := t.TempDir()
	path := filepath.Join(dir, "history")
	if err := os.WriteFile(path, []byte("edited"), 0o600); err != nil {
		t.Fatal(err)
	}
	if err := replaceFile(path, "new", []byte("original"), 0o600); err == nil {
		t.Fatal("replaced an edited file")
	}
	if data, err := os.ReadFile(path); err != nil || string(data) != "edited" {
		t.Fatalf("read after concurrent edit = %q, %v", data, err)
	}
	if files, err := os.ReadDir(dir); err != nil || len(files) != 1 {
		t.Errorf("files after concurrent edit = %v, %v", files, err)
	}
}
