package cli_test

import (
	"os"
	"slices"
	"strconv"
	"strings"
	"sync"
	"testing"
)

func TestRecordRequiresOnePath(t *testing.T) {
	home := setupCLI(t)
	runCLI(t, 2, "", "--record")
	runCLI(t, 2, "", "--record", home, home)
	checkAbsent(t, visitsPath)
}

func TestHistoryRecord(t *testing.T) {
	home := setupCLI(t)
	writeFile(t, "note", "")
	runCLI(t, 0, "", "--record", home)
	t.Setenv("EDITOR", "true")
	runCLI(t, 0, "", "open", "note")
	checkEqual(t, readFile(t, visitsPath), home+"\n")
	checkEqual(t, readFile(t, openedPath), home+"/note\n")
	if info, err := os.Stat(".config/my"); err != nil || info.Mode().Perm() != 0o700 {
		t.Errorf("history directory: %v, %v", info, err)
	}
}

func TestHistoryConcurrentVisits(t *testing.T) {
	home := setupCLI(t)
	record := func(paths ...string) {
		t.Helper()
		start := make(chan struct{})
		var group sync.WaitGroup
		for _, path := range paths {
			group.Go(func() {
				<-start
				if err := myCommand(t.Context(), "--record", path).Run(); err != nil {
					t.Errorf("record %s: %v", path, err)
				}
			})
		}
		close(start)
		group.Wait()
	}
	paths := make([]string, 20)
	for i := range paths {
		paths[i] = home + "/" + strconv.Itoa(i+10)
	}
	record(paths...)
	want := strings.Join(paths, "\n")
	sorted := func(path string) string {
		rows := strings.Split(strings.TrimSuffix(readFile(t, path), "\n"), "\n")
		slices.Sort(rows)
		return strings.Join(rows, "\n")
	}
	checkEqual(t, sorted(visitsPath), want)
	runCLI(t, 0, "", "--record", paths[5])
	if !strings.HasPrefix(readFile(t, visitsPath), paths[5]+"\n") {
		t.Error("repeated visit was not promoted")
	}
	checkEqual(t, sorted(visitsPath), want)
	movePath(t, visitsPath, "visits")
	writeFile(t, "visits", "")
	linkPath(t, home+"/visits", visitsPath)
	record("first", "second", "first")
	if target, err := os.Readlink(visitsPath); err != nil || target != home+"/visits" {
		t.Errorf("visit symlink = %q, %v", target, err)
	}
	checkEqual(t, sorted("visits"), home+"/first\n"+home+"/second")
}

func TestHistoryCanceled(t *testing.T) {
	home := setupHistory(t)
	newGitRepo(t, ".", "main")
	gitRun(t, "switch", "-qc", "topic")
	gitRun(t, "init", "-q", "repo")
	writeFile(t, "notes", "")
	writeFile(t, visitsPath, home+"/repo\n")
	writeFile(t, openedPath, home+"/notes\n")
	stub(t, "record", "touch opened")
	t.Setenv("EDITOR", "record")
	for _, name := range []string{
		"hc", "hd", "hf", "hr", "hb", "history command", "history directory", "history file",
		"history repository", "history branch", "hc copy", "hc rm", "hb go", "hf open", "hr go",
	} {
		writeFile(t, "candidates", "")
		got := bashInitRun(t, 0, `my "$@" || printf '%s|%s' "$?" "$PWD"`, strings.Fields(name)...)
		checkEqual(t, got, "130|"+home)
		if readFile(t, "candidates") == "" {
			t.Errorf("no candidates for %s", name)
		}
	}
	checkEqual(t, gitRun(t, "branch", "--show-current"), "topic")
	checkEqual(t, readFile(t, visitsPath), home+"/repo\n")
	checkEqual(t, readFile(t, openedPath), home+"/notes\n")
	checkEqual(t, readFile(t, historyPath), unwanted)
	checkAbsent(t, "opened", "clipboard")
}

func TestHistoryCleanPaths(t *testing.T) {
	home := setupHistory(t)
	mkdir(t, ".config/my")
	mkdir(t, "work ")
	mkdir(t, "other")
	writeFile(t, "first ", "")
	writeFile(t, "second", "")
	linkPath(t, "loop", "loop")
	t.Setenv("EDITOR", "tee")
	for _, tc := range []struct{ short, kind, path, first, second string }{
		{"hd", "directory", visitsPath, home + "/work ", home + "/other"},
		{"hf", "file", openedPath, home + "/first ", home + "/second"},
	} {
		data := tc.first + "\n" + home + "/gone\n" + home + "/second/gone\n" + tc.second + "\n" + tc.first + "\n"
		if tc.short == "hf" {
			data += home + "\n"
		}
		runCLI(t, 0, data, tc.short, "edit")
		runCLI(t, 0, "", "history", tc.kind, "clean")
		checkEqual(t, readFile(t, tc.path), tc.first+"\n"+tc.second+"\n")
		bad := home + "/gone\n" + strings.Repeat(home+"/loop\n", 2)
		writeFile(t, tc.path, bad)
		checkContains(t, runCLI(t, 1, "", tc.short, "clean").err, home+"/loop")
		checkEqual(t, readFile(t, tc.path), bad)
	}
	checkEqual(t, readFile(t, historyPath), unwanted)
}

func TestHistoryPathRemoval(t *testing.T) {
	home := setupHistory(t)
	file, dir, gone := home+"/My Notes ", home+"/My Notes dir ", home+"/gone my notes"
	writeFile(t, file, "keep")
	mkdir(t, dir)
	mkdir(t, "other dir")
	writeFile(t, "other file", "")
	for _, tc := range []struct{ short, kind, file, path, other string }{
		{"hd", "directory", visitsPath, dir, home + "/other dir"},
		{"hf", "file", openedPath, file, home + "/other file"},
	} {
		writeFile(t, tc.file, tc.path+"\n"+gone+"\n"+tc.other+"\n"+tc.path+"\n")
		writeFile(t, "selection", tc.path+"\x00")
		got := runCLI(t, 0, "", "history", tc.kind, "list")
		checkEqual(t, got.out, tc.path+"\n"+tc.other+"\n")
		runCLI(t, 0, "", tc.short, "copy", "notes")
		checkEqual(t, readFile(t, "clipboard"), tc.path)
		checkEqual(t, readFile(t, "candidates"), tc.path+"\x00"+tc.other)
		checkContains(t, runCLI(t, 0, "n\n", tc.short, "rm").err, "Delete 2 matching history entries?")
		checkEqual(t, readFile(t, "candidates"), tc.path+"\x00"+gone+"\x00"+tc.other)
		checkContains(t, runCLI(t, 2, "", tc.short, "rm", "--matching").err, "my "+tc.short+" rm ")
		checkContains(t, runCLI(t, 2, "", "history", tc.kind, "rm", "--matching").err, "my history "+tc.kind+" rm ")
		got = runCLI(t, 0, "y\n", tc.short, "rm", "--matching", "NOTES", "my")
		checkContains(t, got.err, "Delete 3 matching history entries?")
		checkEqual(t, readFile(t, tc.file), tc.other+"\n")
	}
	checkEqual(t, readFile(t, file), "keep")
	checkEqual(t, readFile(t, historyPath), unwanted)
}

func TestGoDirectoryArgument(t *testing.T) {
	home := setupCLI(t)
	dir := home + "/it's $(touch ran)"
	newGitRepo(t, dir, "main")
	writeFile(t, dir+"/notes", "")
	t.Setenv("OLDPWD", dir)
	for _, flag := range []string{"--ls", "--dir"} {
		checkEqual(t, runCLI(t, 0, "", "go", flag, "-").out, dir+"\n")
		checkEqual(t, runCLI(t, 0, "", "go", flag, "--", dir).out, dir+"\n")
	}
	got := bashInitRun(t, 0, `my go --dir --ls --git-status -- "$1"; pwd -P`, dir)
	checkEqual(t, got, "notes\n## main\n?? notes\n"+dir+"\n")
	checkAbsent(t, "ran")
	t.Setenv("OLDPWD", home+"/gone")
	checkContains(t, runCLI(t, 1, "", "go", "-").err, "my go: not a directory: "+home+"/gone")
	for _, flag := range []string{"--here", "--dirty"} {
		checkContains(t, runCLI(t, 2, "", "go", "--dir", flag).err, "[dir "+flag[2:]+"]")
	}
	stubPicker(t)
	mkdir(t, dir+"/src")
	writeFile(t, ".config/my/dirs", dir+"\n"+dir+"/src\n")
	for _, tc := range []struct{ args, query string }{{"gone", "gone"}, {"--dir gone", "gone"}, {"--dir . .", ". ."}} {
		runCLI(t, 130, "", append([]string{"go"}, strings.Fields(tc.args)...)...)
		checkContains(t, readFile(t, "args"), "\n--query\n"+tc.query+"\n")
	}
	t.Chdir(dir)
	runCLI(t, 130, "", "go", "--here", ".")
	checkContains(t, readFile(t, home+"/args"), "\n--query\n.\n")
	checkContains(t, runCLI(t, 1, "", "go", "--dirty", ".").err, "no other dirty worktrees")
}

func TestHistoryDirectoryPick(t *testing.T) {
	home := setupHistory(t)
	mkdir(t, "work dir")
	linkPath(t, ".", "here")
	path := home + "/work dir\n"
	writeFile(t, visitsPath, home+"\n"+home+"/here\n"+path+"/gone\n")
	for _, name := range []string{"hd go", "go --dir"} {
		runCLI(t, 130, "", strings.Fields(name)...)
		checkEqual(t, readFile(t, "candidates"), path)
		checkEqual(t, readFile(t, "args"), "--prompt\nDirectory > \n--query\n\n"+
			"--scheme=path\n--tiebreak=pathname,index\n--keep-right\n--filepath-word\n--height\n100%\n--no-multi\n"+
			"--header\nEnter: go   Ctrl-V: preview   Ctrl-Y: copy path\n--expect\nctrl-y\n--delimiter\n\\t\n"+
			"--with-shell\nsh -c\n--bind\nctrl-v:toggle-preview\n--preview\nls -A -- {1}\n"+
			"--preview-window\ndown,40%,hidden,wrap\n")
	}
	for _, name := range []string{"hd", "go --dir"} {
		writeFile(t, "selection", "ctrl-y\n"+path)
		runCLI(t, 0, "", strings.Fields(name)...)
		checkEqual(t, readFile(t, "clipboard"), strings.TrimSuffix(path, "\n"))
	}
	writeFile(t, "selection", "\n"+path)
	for _, name := range []string{"hd", "history directory work dir", "go --dir", "h directory work dir"} {
		checkEqual(t, bashInitRun(t, 0, `my "$@"; pwd -P`, strings.Fields(name)...), path)
	}
	checkContains(t, readFile(t, "args"), "\nwork dir\n")

	movePath(t, "selection", "picked")
	writeFile(t, visitsPath, home+"/disk/work\n"+path)
	runCLI(t, 0, "", "--record", home+"/work dir")
	runCLI(t, 130, "", "hd", "go")
	checkEqual(t, readFile(t, "candidates"), path)
	mkdir(t, "disk/work")
	runCLI(t, 130, "", "hd", "go")
	checkEqual(t, readFile(t, "candidates"), path+home+"/disk/work\n")
}

func TestHistoryFileOpen(t *testing.T) {
	home := setupHistory(t)
	writeFile(t, "first", "")
	writeFile(t, "my notes", "")
	stub(t, "record", `printf '%s\n' "$@" >opened`)
	t.Setenv("EDITOR", "record")
	for _, name := range []string{"hf", "history file my notes", "h file", "hf open my notes"} {
		first, notes, gone := home+"/first\n", home+"/my notes\n", home+"/gone\n"
		writeFile(t, openedPath, first+gone+notes)
		writeFile(t, "selection", notes)
		writeFile(t, "opened", "")
		runCLI(t, 0, "", strings.Fields(name)...)
		checkEqual(t, readFile(t, "candidates"), first+notes)
		checkEqual(t, readFile(t, "opened"), notes)
		checkEqual(t, readFile(t, openedPath), notes+first+gone)
	}
	checkEqual(t, readFile(t, "args"), "--prompt\nFile > \n--query\nmy notes\n"+
		"--scheme=path\n--tiebreak=pathname,index\n--keep-right\n--filepath-word\n--no-multi\n--header\nEnter: open\n")
}

func TestHistoryRepositoryList(t *testing.T) {
	home := setupHistory(t)
	repo := home + "/App Repo"
	newGitRepo(t, repo, "main")
	gitRun(t, "-C", repo, "worktree", "add", "-q", "--detach", home+"/linked")
	gitRun(t, "init", "-q", "--separate-git-dir="+home+"/nested.git", repo+"/nested")
	for _, dir := range []string{"ordinary", "App Repo/src", "App Repo/tests", "linked/docs"} {
		mkdir(t, dir)
	}
	writeFile(t, visitsPath, home+"/ordinary\n"+repo+"/src\n"+home+"/linked/docs\n"+home+"/gone\n"+
		repo+"/nested\n"+repo+"/tests\n")
	checkEqual(t, runCLI(t, 0, "", "hr", "list").out, repo+"\n"+repo+"/nested\n")
	checkEqual(t, runCLI(t, 0, "", "history", "repository", "list", "APP", "nested").out, repo+"/nested\n")
	mkdir(t, "--repo")
	literal := home + "/--repo\n"
	writeFile(t, visitsPath, literal)
	for _, action := range []string{"rm", "clean", "purge", "edit", "open"} {
		checkContains(t, runCLI(t, 1, "", "hr", action).err, "History is empty.")
	}
	checkEqual(t, runCLI(t, 0, "", "hd", "list", "--", "--repo").out, literal)
	checkEqual(t, readFile(t, visitsPath), literal)
}

func TestHistoryLinkedWorktree(t *testing.T) {
	home := setupHistory(t)
	repo := home + "/main"
	newGitRepo(t, repo, "main")
	t.Chdir(repo)
	linked := repo + "/.worktrees/topic"
	gitRun(t, "worktree", "add", "-qb", "topic", linked)
	writeFile(t, home+"/"+visitsPath, linked+"\n")
	checkEqual(t, runCLI(t, 0, "", "hr", "list").out, "")
	for _, action := range []string{"go", "copy"} {
		checkContains(t, runCLI(t, 1, "", "hr", action).err, "History is empty.")
	}
	checkEqual(t, runCLI(t, 0, "", "hd", "list").out, linked+"\n")
	checkContains(t, runCLI(t, 0, "", "wt", "list").out, linked)
	t.Chdir(home)
	runCLI(t, 130, "", "go")
	checkContains(t, readFile(t, "candidates"), "[wt] topic  clean\t"+linked)
}

func TestHistoryRepositoryPick(t *testing.T) {
	home := setupHistory(t)
	repo := home + "/my repo"
	gitRun(t, "init", "-q", repo)
	mkdir(t, repo+"/src")
	writeFile(t, visitsPath, repo+"/src\n")
	writeFile(t, "selection", "\x00"+repo+"\x00")
	for _, name := range []string{"hr", "history repository", "h repository my repo", "hr go repo"} {
		checkEqual(t, bashInitRun(t, 0, `my "$@"; pwd -P`, strings.Fields(name)...), repo+"\n")
	}
	checkAbsent(t, "clipboard")
	checkContains(t, readFile(t, "args"), "Enter: go   Ctrl-V: preview   Ctrl-Y: copy path\n")
	writeFile(t, "selection", "ctrl-y\x00"+repo+"\x00")
	runCLI(t, 0, "", "hr")
	checkEqual(t, readFile(t, "clipboard"), repo)
	writeFile(t, "selection", repo+"\x00")
	runCLI(t, 0, "", "history", "repository", "copy", "my", "repo")
	checkEqual(t, readFile(t, "clipboard"), repo)
	checkContains(t, readFile(t, "args"), "\nmy repo\n")
	movePath(t, "selection", "picked")
	t.Chdir(repo + "/src")
	runCLI(t, 130, "", "hr", "go")
	checkEqual(t, readFile(t, home+"/candidates"), repo)
	t.Chdir(repo)
	checkContains(t, runCLI(t, 1, "", "hr").err, "History is empty.")
}

func TestHistoryBranchList(t *testing.T) {
	setupHistory(t)
	runCLI(t, 128, "", "hb", "list")
	newGitRepo(t, ".", "main")
	gitRun(t, "branch", "unused")
	for _, branch := range []string{"feature/login", "gone", "fix/auth"} {
		gitRun(t, "switch", "-qc", branch)
	}
	gitRun(t, "switch", "-q", "--detach")
	gitRun(t, "switch", "-q", "feature/login")
	gitRun(t, "branch", "-d", "gone")
	const branches = "feature/login\nfix/auth\nmain\n"
	checkEqual(t, runCLI(t, 0, "", "hb", "list").out, "* "+branches)
	checkEqual(t, runCLI(t, 0, "", "history", "branch", "list", "AUTH").out, "fix/auth\n")
	gitRun(t, "switch", "-q", "--detach")
	checkEqual(t, runCLI(t, 0, "", "hb", "list").out, branches)
}

func TestHistoryBranchAll(t *testing.T) {
	setupHistory(t)
	t.Setenv("GIT_COMMITTER_DATE", "2024-01-01T00:00:00Z")
	newGitRepo(t, ".", "main")
	t.Setenv("GIT_COMMITTER_DATE", "2024-01-02T00:00:00Z")
	gitRun(t, "worktree", "add", "-qb", "side", "side tree")
	t.Setenv("GIT_COMMITTER_DATE", "2024-01-03T00:00:00Z")
	gitRun(t, "switch", "-qc", "local")
	t.Setenv("GIT_COMMITTER_DATE", "2024-01-04T00:00:00Z")
	gitRun(t, "-C", "side tree", "switch", "-qc", "latest")
	gitRun(t, "worktree", "add", "-qb", "new", "new tree")
	t.Setenv("GIT_COMMITTER_DATE", "2024-01-05T00:00:00Z")
	gitRun(t, "commit", "-qm", "later", "--allow-empty")
	checkEqual(t, runCLI(t, 0, "", "hb", "list").out, "* local\nmain\n")
	checkEqual(t, runCLI(t, 0, "", "hb", "list", "--all").out, "new\nlatest\n* local\nside\nmain\n")
	writeFile(t, "selection", "latest\x00")
	runCLI(t, 0, "", "hb", "copy", "--all")
	checkEqual(t, readFile(t, "clipboard"), "latest")

	wrapGit(t, `[[ $1 == -C && $2 == */'side tree' && $3 == reflog ]] && exit 42
exec "$REAL_GIT" "$@"`)
	checkEqual(t, runCLI(t, 42, "", "hb", "list", "--all").out, "")
}

func TestHistoryBranchPick(t *testing.T) {
	home := setupHistory(t)
	newGitRepo(t, ".", "main")
	gitRun(t, "switch", "-qc", "topic")
	gitRun(t, "worktree", "add", "-qb", "linked", "side tree")
	for _, query := range []string{"edit", "rm", "clean", "purge", "switch", "open"} {
		runCLI(t, 130, "", "hb", query)
		checkContains(t, readFile(t, "args"), "\n"+query+"\n")
	}
	writeFile(t, "selection", "topic\x00")
	runCLI(t, 0, "", "history", "branch", "copy", "topic")
	checkEqual(t, readFile(t, "clipboard"), "topic")
	checkContains(t, readFile(t, "args"), "\ntopic\n")
	writeFile(t, "selection", "ctrl-y\x00main\x00")
	runCLI(t, 0, "", "hb")
	checkEqual(t, readFile(t, "clipboard"), "main")
	checkEqual(t, gitRun(t, "branch", "--show-current"), "topic")
	for _, name := range []string{"hb", "history branch", "h branch", "hb go"} {
		writeFile(t, "selection", "\x00main\x00")
		checkEqual(t, runCLI(t, 0, "", strings.Fields(name)...).out, home+"/.worktrees/main\n")
		checkEqual(t, gitRun(t, "branch", "--show-current"), "topic")
		runCLI(t, 0, "", strings.Fields(name+" to pic")...)
		checkContains(t, readFile(t, "args"), "\nto pic\n")
		writeFile(t, "selection", "\x00linked\x00")
		got := bashInitRun(t, 0, `my "$@"; pwd -P`, strings.Fields(name)...)
		checkEqual(t, got, home+"/side tree\n")
		checkEqual(t, gitRun(t, "branch", "--show-current"), "topic")
	}
}
