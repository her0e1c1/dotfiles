package cli_test

import "testing"

func TestServe(t *testing.T) {
	home := setupCLI(t)
	stub(t, "python3", `printf '[%s]\n' "$@"`)
	stub(t, "docker", `printf '[%s]\n' "$@"`)
	stub(t, "fzf", `tr '\0' '\n' >choices
printf 'api/my spec.yaml\0'`)
	writeFile(t, "config.json", `{"name":"other"}`)
	writeFile(t, "hello world.HTML", "")
	got := runCLI(t, 0, "", "serve")
	checkContains(t, got.err, "http://127.0.0.1:8121/hello%20world.HTML")
	checkEqual(t, got.out, "[-m]\n[http.server]\n[--bind]\n[127.0.0.1]\n[8121]\n[--directory=.]\n")
	checkAbsent(t, "choices")
	mkdir(t, "api")
	writeFile(t, "api/my spec.yaml", "openapi: 3.1.0\n")
	got = runCLI(t, 0, "", "serve", "-p", "9000")
	checkEqual(t, readFile(t, "choices"), "hello world.HTML\napi/my spec.yaml")
	checkContains(t, got.out, "[127.0.0.1:9000:8080]", "["+home+"/api:/usr/share/nginx/html/spec:ro]",
		"[URL=/spec/my%20spec.yaml]", "[swaggerapi/swagger-ui]")
	checkContains(t, runCLI(t, 0, "", "serve", "--redoc").out,
		"[127.0.0.1:8080:80]", "[SPEC_URL=/spec/my%20spec.yaml]", "[redocly/redoc]")
	checkContains(t, runCLI(t, 0, "", "serve", "--html", "api").out, "[--directory=api]")
	writeFile(t, "legacy.json", `{"info":{},"swagger":"2.0"}`)
	checkContains(t, runCLI(t, 0, "", "serve", "legacy.json").out, "[URL=/spec/legacy.json]")
}

func TestServeErrors(t *testing.T) {
	setupCLI(t)
	writeFile(t, "other.yml", "name: other")
	checkContains(t, runCLI(t, 1, "", "serve").err, "no matching files")
	checkContains(t, runCLI(t, 1, "", "serve", "other.yml").err, "no OpenAPI version")
	checkContains(t, runCLI(t, 1, "", "serve", "--openapi", ".").err, "expected an OpenAPI file")
	runCLI(t, 2, "", "serve", "--html", "--redoc")
	runCLI(t, 2, "", "serve", "-p", "65536")
}
