package cli_test

import (
	"bufio"
	"context"
	"io"
	"net/http"
	"os"
	"strings"
	"testing"
	"time"
)

func setupView(t *testing.T) string {
	t.Helper()
	home := setupCLI(t)
	stub(t, "wslview", `echo "opened $*" >&2`)
	return home
}

func startView(t *testing.T, args ...string) (string, string) {
	t.Helper()
	return startServer(t, append([]string{"view"}, args...)...)
}

func startServer(t *testing.T, args ...string) (string, string) {
	t.Helper()
	ctx, cancel := context.WithTimeout(t.Context(), 10*time.Second)
	cmd := myCommand(ctx, args...)
	pipe, err := cmd.StderrPipe()
	if err != nil {
		t.Fatal(err)
	}
	if err := cmd.Start(); err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() {
		cancel()
		if err := cmd.Wait(); err == nil {
			t.Errorf("%q stopped serving", cmd.Args)
		}
	})
	var output string
	log := bufio.NewReader(pipe)
	for {
		line, err := log.ReadString('\n')
		output += line
		if err != nil {
			t.Fatalf("%q: %v\n%s", cmd.Args, err, output)
		}
		if address, ok := strings.CutPrefix(line, "http://"); ok {
			opener, err := log.ReadString('\n')
			if err != nil {
				t.Fatal(err)
			}
			return "http://" + strings.TrimSpace(address), strings.TrimSpace(opener)
		}
	}
}

func openView(t *testing.T, args ...string) string {
	t.Helper()
	address, opener := startView(t, args...)
	checkEqual(t, opener, "opened "+address)
	return address
}

func fetch(t *testing.T, address, host string) (int, string) {
	t.Helper()
	request, err := http.NewRequestWithContext(t.Context(), http.MethodGet, address, http.NoBody)
	if err != nil {
		t.Fatal(err)
	}
	request.Host = host
	response, err := http.DefaultClient.Do(request)
	if err != nil {
		t.Fatal(err)
	}
	body, err := io.ReadAll(response.Body)
	if err != nil {
		t.Error(err)
	}
	if err := response.Body.Close(); err != nil {
		t.Error(err)
	}
	return response.StatusCode, string(body)
}

func fetchBody(t *testing.T, address string) string {
	t.Helper()
	status, body := fetch(t, address, "")
	if status != http.StatusOK {
		t.Errorf("GET %s = %d", address, status)
	}
	return body
}

func TestViewStaticFiles(t *testing.T) {
	setupView(t)
	writeFile(t, "site/index.html", "home page")
	writeFile(t, "site/a page.html", "spaced page")
	checkEqual(t, fetchBody(t, openView(t, "site")), "home page")
	address := openView(t, "site/a page.html")
	checkContains(t, address, "/a%20page.html")
	checkEqual(t, fetchBody(t, address), "spaced page")
	checkContains(t, runCLI(t, 1, "", "view", "missing.html").err, "missing.html")
}

func TestViewSpec(t *testing.T) {
	home := setupView(t)
	const spec = "openapi: 3.1.0\n"
	writeFile(t, "api/v1/spec.YAML", spec)
	writeFile(t, "api/common.yaml", "shared schema")
	for _, path := range []string{"api/v1/spec.YAML", home + "/api/v1/spec.YAML"} {
		address := openView(t, path)
		checkContains(t, fetchBody(t, address), `SwaggerUIBundle({url: "/api/v1/spec.YAML"`)
		checkEqual(t, fetchBody(t, address+"api/v1/spec.YAML"), spec)
		checkEqual(t, fetchBody(t, address+"api/common.yaml"), "shared schema")
	}
	mkdir(t, "elsewhere")
	t.Chdir("elsewhere")
	address := openView(t, "../api/v1/spec.YAML")
	checkContains(t, fetchBody(t, address), `SwaggerUIBundle({url: "/spec.YAML"`)
	checkEqual(t, fetchBody(t, address+"spec.YAML"), spec)
}

func TestViewCandidates(t *testing.T) {
	home := setupView(t)
	stubPicker(t)
	writeFile(t, "config.yaml", "name: openapi\n")
	writeFile(t, "docs/guide.HTML", "guide")
	writeFile(t, "old.json", "{\n  \"swagger\": \"2.0\"\n}\n")
	writeFile(t, "spec.yml", "openapi: 3.0.3\n")
	writeFile(t, home+"/selection", "spec.yml\n")
	checkContains(t, fetchBody(t, openView(t)), `{url: "/spec.yml"`)
	checkEqual(t, readFile(t, home+"/candidates"), "docs/guide.HTML\nold.json\nspec.yml\n")
	checkEqual(t, readFile(t, home+"/args"), "--select-1\n--exit-0\n--prompt\nView > \n--no-multi\n")
}

func TestViewUnreadableDirectory(t *testing.T) {
	if os.Geteuid() == 0 {
		t.Skip("root reads every directory")
	}
	home := setupView(t)
	stubPicker(t)
	mkdir(t, "locked")
	writeFile(t, "page.html", "readable")
	writeFile(t, home+"/selection", "page.html\n")
	denyAccess(t, "locked")
	checkEqual(t, fetchBody(t, openView(t)), "readable")
}

func TestViewServer(t *testing.T) {
	setupView(t)
	stub(t, "wslview", "exit 3")
	writeFile(t, "page.html", "still here")
	address, opener := startView(t, "page.html")
	checkContains(t, opener, "Could not open the browser")
	checkEqual(t, fetchBody(t, address), "still here")
	if status, body := fetch(t, address, "attacker.example"); status != http.StatusForbidden {
		t.Errorf("foreign Host = %d %q, want 403", status, body)
	}
}
