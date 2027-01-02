package open

import (
	"context"
	"errors"
	"fmt"
	"html/template"
	"log"
	"net"
	"net/http"
	"net/url"
	"os"
	"os/exec"
	"path/filepath"
	"slices"
	"strings"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/desktop"
	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/history"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
)

const swaggerPage = `<!DOCTYPE html>
<html lang="en">
<meta charset="utf-8">
<title>{{.}}</title>
<link rel="stylesheet" href="https://cdn.jsdelivr.net/npm/swagger-ui-dist@5.36.0/swagger-ui.css"
  integrity="sha384-z/AtSaOHGn5MJ5auAHXUypohywlIWLBZo1jeGmhdpVIbCnFhxAH92cwdV41oyINc" crossorigin="anonymous">
<div id="swagger-ui"></div>
<script src="https://cdn.jsdelivr.net/npm/swagger-ui-dist@5.36.0/swagger-ui-bundle.js"
  integrity="sha384-fUpRgC19yPykTqzdrUbdAg8NTiu16NEKf9U12J+IJWCg8/1mEI8f2+PEIz60Wyd+" crossorigin="anonymous"></script>
<script>SwaggerUIBundle({url: {{.}}, dom_id: "#swagger-ui"})</script>
</html>
`

type view struct {
	root, path string
	spec       bool
}

func serveInBrowser(ctx context.Context, pick picker.Picker, args []string) error {
	if len(args) == 0 {
		files, err := viewCandidates(ctx)
		if err != nil {
			return err
		}
		selected, err := pick.One(ctx, files, picker.Auto("View", "view"))
		if err != nil {
			return err
		}
		args = []string{selected}
	}
	target, err := resolveView(args[0])
	if err != nil {
		return err
	}
	if fsutil.RegularFile(args[0]) {
		history.Record(args[0])
	}
	return target.serve(ctx)
}

func viewCandidates(ctx context.Context) ([]string, error) {
	pages, err := ripgrep(ctx, "--files", "--sort", "path", "--iglob", "*.{htm,html}")
	if err != nil {
		return nil, err
	}
	specs, err := ripgrep(ctx, "--files-with-matches", "--no-messages", "--sort", "path",
		"--iglob", "*.{json,yaml,yml}", "-e", `^\s*["']?(openapi|swagger)["']?\s*:\s*["']?[23]\.`)
	return slices.Concat(pages, specs), err
}

func resolveView(file string) (view, error) {
	info, err := os.Stat(file)
	if err != nil {
		return view{}, err
	}
	if info.IsDir() {
		return view{root: file, path: "/", spec: false}, nil
	}
	file, err = filepath.Abs(file)
	if err != nil {
		return view{}, err
	}
	root, name := filepath.Split(file)
	spec := slices.Contains([]string{".json", ".yaml", ".yml"}, strings.ToLower(filepath.Ext(file)))
	if spec {
		current, err := os.Getwd()
		if err != nil {
			return view{}, err
		}
		if relative, err := filepath.Rel(current, file); err == nil && filepath.IsLocal(relative) {
			root, name = current, relative
		}
	}
	return view{root: root, path: (&url.URL{Path: "/" + name}).EscapedPath(), spec: spec}, nil
}

func (v view) serve(ctx context.Context) error {
	var config net.ListenConfig
	listener, err := config.Listen(ctx, "tcp", "127.0.0.1:0")
	if err != nil {
		return err
	}
	host := listener.Addr().String()
	address := "http://" + host + v.path
	if v.spec {
		address = "http://" + host + "/"
	}
	if _, err := fmt.Fprintln(os.Stderr, address); err != nil {
		return err
	}
	go func() {
		if err := desktop.OpenURL(ctx, address); err != nil {
			log.New(os.Stderr, "", 0).Print("Could not open the browser: ", err)
		}
	}()
	const headerTimeout = 10 * time.Second
	server := http.Server{Handler: v.handler(host), ReadHeaderTimeout: headerTimeout}
	return server.Serve(listener)
}

func (v view) handler(host string) http.Handler {
	files := http.FileServerFS(os.DirFS(v.root))
	page := template.Must(template.New("").Parse(swaggerPage))
	return http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		switch {
		case r.Host != host:
			http.Error(w, "Forbidden", http.StatusForbidden)
		case v.spec && r.URL.Path == "/":
			if err := page.Execute(w, v.path); err != nil {
				log.New(os.Stderr, "", 0).Print(err)
			}
		default:
			files.ServeHTTP(w, r)
		}
	})
}

func ripgrep(ctx context.Context, args ...string) ([]string, error) {
	cmd := exec.CommandContext(ctx, "rg", args...)
	cmd.Stderr = os.Stderr
	out, err := cmd.Output()
	exit, failed := errors.AsType[*exec.ExitError](err)
	if failed && (exit.ExitCode() == 1 || exit.ExitCode() == 2) {
		err = nil
	}
	if err != nil || len(out) == 0 {
		return nil, err
	}
	return strings.Split(strings.TrimRight(string(out), "\n"), "\n"), nil
}
