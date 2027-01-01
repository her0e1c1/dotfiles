package files

import (
	"context"
	"fmt"
	"html/template"
	"log"
	"net"
	"net/http"
	"net/url"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/spf13/cobra"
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

func viewCommand(pick picker.Picker) *cobra.Command {
	return &cobra.Command{
		Use:   "view [--] [path]",
		Short: "Open an HTML or OpenAPI file in the browser",
		Args:  cobra.MaximumNArgs(1),
		Long: `Serve a file or directory on a free loopback port and open it in the browser.
Without a path, pick an HTML or OpenAPI file in fzf. A single match opens directly.
YAML and JSON files open in Swagger UI, which loads from a CDN and needs network access.
Other files and directories are served as they are.

While it runs, any local process can read the whole served directory, including hidden files such as .env.
A directory serves itself and a file serves the directory that contains it.
An OpenAPI file below the current directory serves the current directory, so $ref can reach parent directories.
Press Ctrl-C to stop.`,
		RunE: func(cmd *cobra.Command, args []string) error {
			ctx := cmd.Context()
			if len(args) == 0 {
				files, err := viewCandidates(ctx)
				if err != nil {
					return err
				}
				selected, err := picker.One(ctx, pick, picker.Strings(files), picker.Auto("View"))
				if err != nil {
					return err
				}
				args = []string{selected}
			}
			target, err := resolveView(args[0])
			if err != nil {
				return err
			}
			return target.serve(ctx)
		},
	}
}

func viewCandidates(ctx context.Context) ([]string, error) {
	pages, err := ripgrep(ctx, nil, "--files", "--sort", "path", "--iglob", "*.{htm,html}")
	if err != nil {
		return nil, err
	}
	specs, err := ripgrep(ctx, nil, "--files-with-matches", "--no-messages", "--sort", "path",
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
		if err := shell.OpenURL(ctx, address); err != nil {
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
