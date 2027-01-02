package cli_test

import (
	"strings"
	"testing"
)

const dockerContextCase = `'context inspect --format {{.Name}} {{ (index .Endpoints "docker").Host }}')
  if [[ -n $changed && -e change ]]; then echo "$changed"
  else echo "${target_context-dev ${endpoint:-unix:///var/run/docker.sock}}"; fi
  [[ -z $changed ]] || : >change
  : >inspected
  exit "${context_status:-0}" ;;`

func setupMaintenance(t *testing.T) {
	t.Helper()
	setupCLI(t)
	t.Setenv("target_context", "dev ssh://host")
	stub(t, "docker", `echo "$*" >>calls
case "$*" in
`+dockerContextCase+`
"system df") echo "Docker disk usage"; exit "${df_status:-0}" ;;
"container ls --all --no-trunc --format {{.ID}} {{.Names}} ({{.State}})" | \
"network ls --filter type=custom --no-trunc --format {{.ID}} {{json .Name}}" | \
"volume ls --format {{.Name}} ({{.Driver}})")
  cat "$1"
  [[ $fail_list != "$1" ]] || { echo "failed to list $1" >&2; exit 17; } ;;
"builder prune "*|"image prune "*|"network prune "*|"container rm "*|"network rm "*|"volume rm "*)
  echo "$*" >>changes
  [[ $fail_change != "$1" ]] || exit 19 ;;
*) exit 99 ;;
esac`)
	writeFile(t, "container", "c1 web (running)\nc2 worker (exited)\n")
	writeFile(t, "network", "n1 \"project_default\"\n")
	writeFile(t, "volume", "project_db (local)\nv2 (local)\n")
}

func TestDockerMaintenanceArguments(t *testing.T) {
	setupMaintenance(t)
	for _, action := range []string{"usage", "clean", "purge"} {
		runCLI(t, 2, "y\n", "d", action, "shop")
		runCLI(t, 2, "y\n", "d", "--here", action)
		runCLI(t, 2, "y\n", "d", action, "--here")
	}
	checkAbsent(t, "calls")
	checkEqual(t, runCLI(t, 0, "", "d", "usage").out, "Docker disk usage\n")
	checkEqual(t, readFile(t, "calls"), "system df\n")
	t.Setenv("df_status", "8")
	runCLI(t, 8, "", "docker", "usage")
}

func TestDockerMaintenance(t *testing.T) {
	for _, tc := range []struct {
		action, changed, fail, commands string
		preview                         []string
	}{
		{"clean", "staging ssh://host", "builder", `builder prune --builder dev --all --force
image prune --force
network prune --force
`, []string{"build cache", "dangling images", "unused custom networks"}},
		{"purge", "dev ssh://other", "container", `container rm --force -- c1 c2
network rm --force -- n1
volume rm --force -- project_db v2
`, []string{"c1 web (running)", "c2 worker (exited)", `n1 "project_default"`, "project_db", "v2", "named volumes"}},
	} {
		t.Run(tc.action, func(t *testing.T) {
			setupMaintenance(t)
			for _, answer := range []string{"", "n\n", "\n", "yes\n"} {
				res := runCLI(t, 0, answer, "d", tc.action)
				checkContains(t, res.err, "dev ssh://host", "y/N")
				checkContains(t, res.err, tc.preview...)
			}
			t.Setenv("context_status", "5")
			checkContains(t, runCLI(t, 1, "y\n", "d", tc.action).err, "Docker context")
			t.Setenv("context_status", "")
			t.Setenv("target_context", "")
			runCLI(t, 1, "y\n", "d", tc.action)
			t.Setenv("target_context", "dev ssh://host")
			checkWriteFailure(t, "y\n", 2, "d", tc.action)
			t.Setenv("changed", tc.changed)
			checkContains(t, runCLI(t, 1, "y\n", "d", tc.action).err,
				`Docker target changed from "dev ssh://host" to "`+tc.changed+`"`)
			checkAbsent(t, "changes")

			t.Setenv("changed", "")
			t.Setenv("fail_change", tc.fail)
			runCLI(t, 19, "y\n", "d", tc.action)
			first, _, _ := strings.Cut(tc.commands, "\n")
			checkEqual(t, readFile(t, "changes"), first+"\n")
			writeFile(t, "changes", "")
			t.Setenv("fail_change", "")
			runCLI(t, 0, "Y\n", "docker", tc.action)
			checkEqual(t, readFile(t, "changes"), tc.commands)
		})
	}
}

func TestDockerPurgeLists(t *testing.T) {
	setupMaintenance(t)
	for _, kind := range []string{"container", "network", "volume"} {
		t.Setenv("fail_list", kind)
		checkEqual(t, runCLI(t, 17, "y\n", "d", "purge").err, "failed to list "+kind+"\n")
		writeFile(t, kind, "")
	}
	t.Setenv("fail_list", "")
	writeFile(t, "volume", "broken\n")
	checkContains(t, runCLI(t, 1, "y\n", "d", "purge").err, "invalid volume")
	writeFile(t, "volume", "")
	empty := runCLI(t, 0, "y\n", "d", "purge")
	checkContains(t, empty.out, "No matching Docker resources")
	checkEqual(t, empty.err, "")
	checkAbsent(t, "changes")
	writeFile(t, "volume", "orphan (local)\n")
	runCLI(t, 0, "y\n", "d", "purge")
	checkEqual(t, readFile(t, "changes"), "volume rm --force -- orphan\n")
}

func TestDockerPurgeScopes(t *testing.T) {
	const (
		label        = " --filter label=com.docker.compose.project"
		volume       = "volume ls --format {{.Name}} ({{.Driver}})"
		unused       = volume + " --filter dangling=true"
		removeVolume = "volume rm --force -- project_db\n"
	)
	for _, tc := range []struct {
		flags, lists, changes string
	}{
		{"--compose", "container ls --all --no-trunc --format {{.ID}} {{.Names}} ({{.State}})" + label + "\n" +
			"network ls --filter type=custom --no-trunc --format {{.ID}} {{json .Name}}" + label + "\n" +
			volume + label + "\n", "container rm --force -- c1\nnetwork rm --force -- n1\n" + removeVolume},
		{"-v", unused + "\n", removeVolume},
		{"--compose --volumes", unused + label + "\n", removeVolume},
	} {
		t.Run(tc.flags, func(t *testing.T) {
			setupCLI(t)
			stub(t, "docker", `case "$*" in
`+dockerContextCase+`
esac
case "$2" in
ls) echo "$*" >>lists
  case "$1" in
  container) echo "c1 app (running)" ;;
  network) echo 'n1 "project_default"' ;;
  volume) echo "project_db (local)" ;;
  esac ;;
rm) echo "$*" >>changes ;;
*) exit 99 ;;
esac`)
			args := append([]string{"docker", "purge"}, strings.Fields(tc.flags)...)
			preview := runCLI(t, 0, "n\n", args...)
			checkEqual(t, readFile(t, "lists"), tc.lists)
			checkContains(t, preview.err, "project_db", "y/N")
			if tc.changes == removeVolume && strings.Contains(preview.err, "killed") {
				t.Fatal(preview.err)
			}
			checkAbsent(t, "changes")
			runCLI(t, 0, "y\n", args...)
			checkEqual(t, readFile(t, "changes"), tc.changes)
		})
	}
}
