package main

import (
	"path/filepath"
	"testing"
)

func TestTargetProject(t *testing.T) {
	for data, want := range map[string]string{
		"":                           "",
		"GOOGLE_CLOUD_PROJECT=app\n": "app",
		"  export GOOGLE_CLOUD_PROJECT = 'my-app' # x":           "my-app",
		"GOOGLE_CLOUD_PROJECT=old\nGOOGLE_CLOUD_PROJECT=\"new\"": "new",
		"GOOGLE_CLOUD_PROJECT=old\nGOOGLE_CLOUD_PROJECT=":        "",
		"MY_GOOGLE_CLOUD_PROJECT=dev\n#GOOGLE_CLOUD_PROJECT=app": "",
	} {
		path := filepath.Join(t.TempDir(), "target.env")
		writeFile(t, path, data)
		if got := targetProject(path); got != want {
			t.Errorf("targetProject(%q) = %q, want %q", data, got, want)
		}
	}
}

func setupEnv(t *testing.T) string {
	t.Helper()
	home := setupCLI(t)
	for _, key := range []string{
		"DOCKER_CONTEXT", "DOCKER_HOST", "GCP_TARGET", "KUBECONFIG", "CLOUDSDK_CORE_PROJECT", "CLOUDSDK_ACTIVE_CONFIG_NAME",
	} {
		t.Setenv(key, "")
	}
	writeFile(t, ".config/gcp/site.env", `GOOGLE_CLOUD_PROJECT=old-project
export GOOGLE_CLOUD_PROJECT = "demo-project" # shared
MYSQL_PWD=secret
MYSQL_USER=$(touch unexpected)`)
	t.Setenv("configs", `[{"path":"/work tree/mise.toml","tools":["secret"]},{"path":"/global.toml"}]`)
	for tool, reply := range map[string]string{
		"mise": `echo "$configs"`, "docker": `echo "${DOCKER_CONTEXT:-desktop-linux}"`,
		"kubectl": `if read -r line; then echo "consumed input" >>"$HOME/calls"; fi
echo secret >&2
echo gke-demo`,
	} {
		stub(t, tool, `echo "${0##*/} $*" >>"$HOME/calls"
[[ -z $unavailable ]] || exit 1
`+reply)
	}
	return home
}

func TestEnvReport(t *testing.T) {
	home := setupEnv(t)
	checkContains(t, runCLI(t, 2, "", "env", "extra").err, `unknown command "extra" for "my env"`)
	checkAbsent(t, "calls")
	gitRun(t, "init", "-q", "-b", "feature", "work tree")
	t.Chdir("work tree")
	gitRun(t, "remote", "add", "origin", "https://user:secret@example.invalid/project")
	mkdir(t, "nested")
	t.Chdir("nested")
	t.Setenv("GCP_TARGET", "site")
	report := runCLI(t, 0, "keep this input\n", "env")
	checkEqual(t, report.err, "")
	checkEqual(t, report.out, "mise     /work tree/mise.toml, /global.toml\nGit      "+home+`/work tree (feature)
Docker   desktop-linux
GCP      target=site project=demo-project
kubectl  gke-demo
`)
	checkEqual(t, readFile(t, home+"/calls"),
		"mise config ls --json\ndocker context show\nkubectl config current-context\n")
	checkAbsent(t, "unexpected")
}

func TestEnvStreaming(t *testing.T) {
	setupEnv(t)
	stub(t, "docker", "cat rows >early; echo desktop-linux")
	runCmd(t, 0, "", "sh", "-c", "my env >rows")
	checkEqual(t, readFile(t, "early"), "mise     /work tree/mise.toml, /global.toml\nGit      no worktree\n")
}

func TestEnvDetached(t *testing.T) {
	home := setupEnv(t)
	gitRun(t, "init", "-qb", "main")
	gitRun(t, "commit", "-qm", "initial", "--allow-empty")
	gitRun(t, "switch", "-q", "--detach")
	t.Setenv("CLOUDSDK_ACTIVE_CONFIG_NAME", "local")
	checkContains(t, runCLI(t, 0, "", "env").out,
		"Git      "+home+" (detached "+gitRun(t, "rev-parse", "--short", "HEAD")+")",
		"GCP      target=none config=local", "kubectl  no target")
	checkEqual(t, readFile(t, "calls"), "mise config ls --json\ndocker context show\n")
}

func TestEnvOverrides(t *testing.T) {
	setupEnv(t)
	t.Setenv("GCP_TARGET", "site")
	t.Setenv("CLOUDSDK_CORE_PROJECT", "other-project")
	t.Setenv("KUBECONFIG", "/secret")
	t.Setenv("DOCKER_HOST", "ssh://user:secret@example.invalid")
	checkEqual(t, runCLI(t, 0, "", "env").out, `mise     /work tree/mise.toml, /global.toml
Git      no worktree
Docker   DOCKER_HOST override
GCP      target=site project=other-project (CLOUDSDK_CORE_PROJECT)
kubectl  blocked (KUBECONFIG set)
`)
	t.Setenv("DOCKER_CONTEXT", "remote")
	checkEqual(t, dockerContext(t.Context()), "remote")
	checkEqual(t, readFile(t, "calls"), "mise config ls --json\ndocker context show\n")
}

func TestCloudContextSkipsKubectl(t *testing.T) {
	setupEnv(t)
	writeFile(t, ".config/gcp/site.env", "MYSQL_PWD=secret\n")
	for _, tc := range []struct{ target, gcp, kubectl string }{
		{"", "target=none project=none", "no target"},
		{"../secret", "invalid target", "blocked (invalid target)"},
		{"missing", "missing (missing target file)", "blocked (missing target file)"},
		{"site", "target=site project=unset", "blocked (project unset)"},
	} {
		t.Setenv("GCP_TARGET", tc.target)
		gcp, kubectl := cloudContext(t.Context())
		checkEqual(t, gcp, tc.gcp)
		checkEqual(t, kubectl, tc.kubectl)
	}
	checkAbsent(t, "calls")
}

func TestEnvUnavailable(t *testing.T) {
	setupEnv(t)
	t.Setenv("configs", "[]")
	checkEqual(t, miseConfigs(t.Context()), "none")
	t.Setenv("configs", "secret")
	checkEqual(t, miseConfigs(t.Context()), "unavailable")
	t.Setenv("GCP_TARGET", "site")
	t.Setenv("unavailable", "1")
	checkContains(t, runCLI(t, 0, "", "env").out, "mise     unavailable", "Docker   unavailable",
		"GCP      target=site project=demo-project", "kubectl  unavailable")
}
