package files

import (
	"context"
	"errors"
	"fmt"
	"net/url"
	"os"
	"os/exec"
	"path/filepath"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

type serveOptions struct {
	html, openapi, redoc bool
	port                 uint16
}

func serveCommand() *cobra.Command {
	var opts serveOptions
	cmd := &cobra.Command{
		Use:   "serve [path]",
		Short: "Preview HTML or OpenAPI on localhost",
		Long: `Preview HTML with python3 or OpenAPI with Docker on 127.0.0.1.
Pass a directory to serve static files or a file to serve its containing directory.
Without a path, search with rg for HTML and YAML/JSON with an openapi or swagger
version. Start a single match directly or choose among matches with fzf.
The whole selected directory is accessible locally. Stop with Ctrl-C.`,
		Example: `  my serve
  my serve --html dist -p 9000
  my serve --openapi
  my serve --redoc api.yaml`,
		Args: cobra.MaximumNArgs(1),
		RunE: func(cmd *cobra.Command, args []string) error {
			if len(args) == 1 {
				return opts.start(cmd.Context(), args[0])
			}
			path, err := opts.target(cmd.Context())
			if err != nil {
				return err
			}
			return opts.serveFile(cmd.Context(), path)
		},
	}
	flags := cmd.Flags()
	flags.BoolVar(&opts.html, "html", false, "Serve static files with python3")
	flags.BoolVar(&opts.openapi, "openapi", false, "Preview OpenAPI with Swagger UI")
	flags.BoolVar(&opts.redoc, "redoc", false, "Preview OpenAPI with ReDoc")
	flags.Uint16VarP(&opts.port, "port", "p", 0, "Local port (HTML 8121, OpenAPI 8080)")
	cmd.MarkFlagsMutuallyExclusive("html", "openapi", "redoc")
	return cmd
}

func (o serveOptions) target(ctx context.Context) (string, error) {
	var paths []string
	if !o.isAPI() {
		html, err := serveMatches(ctx, "--files", "--iglob", "*.{htm,html}")
		if err != nil {
			return "", err
		}
		paths = html
	}
	if !o.html {
		specs, err := serveMatches(ctx, "--files-with-matches", "--iglob", "*.{json,yaml,yml}", specPattern, ".")
		if err != nil {
			return "", err
		}
		for _, spec := range specs {
			paths = append(paths, filepath.Clean(spec))
		}
	}
	switch len(paths) {
	case 0:
		return "", errors.New("my serve: no matching files. Pass a path explicitly")
	case 1:
		return paths[0], nil
	default:
		selected, err := fzf.PickIndices(ctx, paths, "Serve", nil, "--no-multi")
		if err != nil {
			return "", err
		}
		return paths[selected[0]], nil
	}
}

const specPattern = `(^\s*|[,{]\s*)["']?(openapi|swagger)["']?\s*:\s*["']?[23]\.`

func serveMatches(ctx context.Context, args ...string) ([]string, error) {
	args = append([]string{"--no-config", "--null", "--sort", "path", "--no-require-git"}, args...)
	out, err := process.Output(ctx, "rg", args...)
	if exit, ok := errors.AsType[*exec.ExitError](err); ok && exit.ExitCode() == 1 {
		return nil, nil
	}
	if err != nil {
		return nil, err
	}
	return strings.Split(strings.TrimSuffix(out, "\x00"), "\x00"), nil
}

func (o serveOptions) start(ctx context.Context, path string) error {
	info, err := os.Stat(path)
	if err != nil {
		return err
	}
	if info.IsDir() {
		if o.isAPI() {
			return errors.New("my serve: expected an OpenAPI file")
		}
		return o.static(ctx, path, "")
	}
	if !info.Mode().IsRegular() {
		return fmt.Errorf("my serve: expected a regular file or directory: %s", path)
	}
	if !o.html && !o.isAPI() {
		if err := checkServeFile(ctx, path); err != nil {
			return err
		}
	}
	return o.serveFile(ctx, path)
}

func (o serveOptions) isAPI() bool { return o.openapi || o.redoc }

func (o serveOptions) serveFile(ctx context.Context, path string) error {
	dir, file := filepath.Dir(path), url.PathEscape(filepath.Base(path))
	if o.html || (!o.isAPI() && isHTML(path)) {
		return o.static(ctx, dir, file)
	}
	return o.api(ctx, dir, file)
}

func isHTML(path string) bool {
	ext := strings.ToLower(filepath.Ext(path))
	return ext == ".html" || ext == ".htm"
}

func checkServeFile(ctx context.Context, path string) error {
	switch strings.ToLower(filepath.Ext(path)) {
	case ".html", ".htm":
		return nil
	case ".yaml", ".yml", ".json":
		matches, err := serveMatches(ctx, "--files-with-matches", specPattern, "--", path)
		if err != nil {
			return err
		}
		if len(matches) == 0 {
			return errors.New("my serve: no OpenAPI version found. Use --openapi to force Swagger UI")
		}
		return nil
	default:
		return errors.New("my serve: unknown file type. Use --html, --openapi or --redoc")
	}
}

func (o serveOptions) address(defaultPort uint16, file string) (string, error) {
	if o.port == 0 {
		o.port = defaultPort
	}
	port := strconv.Itoa(int(o.port))
	_, err := fmt.Fprintf(os.Stderr, "http://127.0.0.1:%s/%s\n", port, file)
	return port, err
}

func (o serveOptions) static(ctx context.Context, dir, file string) error {
	const defaultPort = 8121
	port, err := o.address(defaultPort, file)
	if err != nil {
		return err
	}
	return process.Run(ctx, "python3", "-m", "http.server", "--bind", "127.0.0.1", port, "--directory="+dir)
}

func (o serveOptions) api(ctx context.Context, dir, file string) error {
	root, err := filepath.Abs(dir)
	if err != nil {
		return err
	}
	image, variable, port := "swaggerapi/swagger-ui", "URL", "8080"
	if o.redoc {
		image, variable, port = "redocly/redoc", "SPEC_URL", "80"
	}
	const defaultPort = 8080
	host, err := o.address(defaultPort, "")
	if err != nil {
		return err
	}
	return process.Run(ctx, "docker", "run", "--rm", "-p", "127.0.0.1:"+host+":"+port,
		"-v", root+":/usr/share/nginx/html/spec:ro", "-e", variable+"=/spec/"+file, image)
}
