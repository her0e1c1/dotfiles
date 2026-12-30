package cli_test

import "testing"

func TestView(t *testing.T) {
	home := setupCLI(t)
	stub(t, "w3m", `printf '[%s]\n' "$@"`)
	stub(t, "docker", `printf '[%s]\n' "$@"`)
	stub(t, "fzf", `tr '\0' '\n' >choices
printf 'api/my spec.yaml\0'`)
	writeFile(t, "config.json", `{"name":"other"}`)
	writeFile(t, "hello world.HTML", "")
	got := runCLI(t, 0, "", "view", "-t")
	checkEqual(t, got.out, "["+home+"/hello world.HTML]\n")
	checkAbsent(t, "choices")
	mkdir(t, "api")
	writeFile(t, "api/my spec.yaml", "openapi: 3.1.0\n")
	got = runCLI(t, 0, "", "view", "-p", "9000")
	checkEqual(t, readFile(t, "choices"), "hello world.HTML\napi/my spec.yaml")
	checkContains(t, got.out, "[127.0.0.1:9000:8080]", "["+home+"/api:/usr/share/nginx/html/spec:ro]",
		"[URL=/spec/my%20spec.yaml]", "[swaggerapi/swagger-ui]")
	checkContains(t, runCLI(t, 0, "", "view", "--redoc").out,
		"[127.0.0.1:8080:80]", "[SPEC_URL=/spec/my%20spec.yaml]", "[redocly/redoc]")
	checkContains(t, runCLI(t, 0, "", "view", "-t", "--html", "api").out, "/api/index.html]")
	writeFile(t, "legacy.json", `{"info":{},"swagger":"2.0"}`)
	checkContains(t, runCLI(t, 0, "", "view", "legacy.json").out, "[URL=/spec/legacy.json]")
}

func TestViewErrors(t *testing.T) {
	setupCLI(t)
	writeFile(t, "other.yml", "name: other")
	checkContains(t, runCLI(t, 1, "", "view").err, "no matching files")
	checkContains(t, runCLI(t, 1, "", "view", "other.yml").err, "no OpenAPI version")
	checkContains(t, runCLI(t, 1, "", "view", "--openapi", ".").err, "expected a file for --openapi")
	runCLI(t, 2, "", "view", "--html", "--redoc")
	runCLI(t, 2, "", "view", "-p", "65536")
}

func TestViewCSV(t *testing.T) {
	setupCLI(t)
	stub(t, "csvlens", `printf '[%s]\n' "$@"`)
	writeFile(t, "-a b.csv", "name\nAda\n")
	writeFile(t, "api.yml", "openapi: 3.0.0")
	checkEqual(t, runCLI(t, 0, "", "view", "--tui").out, "[--]\n[-a b.csv]\n")
	writeFile(t, "site.html", "")
	checkEqual(t, runCLI(t, 0, "", "view", "--csv", "-t").out, "[--]\n[-a b.csv]\n")
	checkContains(t, runCLI(t, 1, "", "view", "-t", "api.yml").err, "requires a browser")
	runCLI(t, 2, "", "view", "-t", "-p", "9000")
}

func TestViewMySQL(t *testing.T) {
	setupCLI(t)
	stub(t, "docker", `printf '[%s]\n' "$@"`)
	stub(t, "mycli", `printf '[%s]\n' "$@"`)
	checkContains(t, runCLI(t, 0, "", "view", "--mysql").out,
		"[ADMINER_DEFAULT_SERVER=host.docker.internal:3306]", "[adminer:6.3.2]")
	checkContains(t, runCLI(t, 0, "", "view", "mysql://db:3307", "-p", "9001").out,
		"[127.0.0.1:9001:8080]", "[ADMINER_DEFAULT_SERVER=db:3307]")
	checkEqual(t, runCLI(t, 0, "", "view", "--mysql", "-t", "db").out, "[--host]\n[db]\n[--port]\n[3306]\n")
	checkEqual(t, runCLI(t, 0, "", "view", "-t", "mysql://localhost:3307").out,
		"[--host]\n[localhost]\n[--port]\n[3307]\n")
	runCLI(t, 1, "", "view", "mysql://db:70000")
	got := runCLI(t, 1, "", "view", "mysql://user:secret@db")
	checkEqual(t, got.err, "my view: expected MySQL host[:port] without credentials\n")
}
