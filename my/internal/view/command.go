package view

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

const (
	html    = "html"
	csvFile = "csv"
	openapi = "openapi"
	redoc   = "redoc"
	mysql   = "mysql"
)

type options struct {
	format string
	tui    bool
	port   uint16
}

func Command() *cobra.Command {
	var opts options
	cmd := &cobra.Command{
		Use:   "view [path | mysql://host:port]",
		Short: "View HTML, OpenAPI, CSV or MySQL in a browser or terminal",
		Long: `Open a local browser preview. Stop the server with Ctrl-C.
With no path, rg finds HTML, CSV and likely OpenAPI files. A single match
opens directly. Choose among multiple files with fzf. Format flags narrow
the search or override detection for an explicit path.

HTML and OpenAPI expose the containing directory on loopback. CSV shows
only the selected table and treats the first row as headers. Docker runs
Swagger UI, ReDoc and Adminer. Enter MySQL credentials in the viewer.
For a local database, Adminer connects via host.docker.internal.

Terminal mode uses w3m for HTML, csvlens for CSV and mycli for MySQL.
OpenAPI is browser-only.`,
		Example: `  my view
  my view dist -p 9000
  my view --openapi
  my view --redoc api.yaml
  my view -t sales.csv
  my view --mysql localhost:3307
  my view -t mysql://db:3306`,
		Args: cobra.MaximumNArgs(1),
		RunE: func(cmd *cobra.Command, args []string) error {
			for _, key := range []string{html, csvFile, openapi, redoc, mysql} {
				if value, err := cmd.Flags().GetBool(key); err != nil {
					return err
				} else if value {
					opts.format = key
				}
			}
			return opts.run(cmd.Context(), args)
		},
	}
	f := cmd.Flags()
	f.Bool(html, false, "View a static file or directory")
	f.Bool(csvFile, false, "View a CSV table")
	f.Bool(openapi, false, "View OpenAPI in Swagger UI")
	f.Bool(redoc, false, "View OpenAPI in ReDoc")
	f.Bool(mysql, false, "View MySQL at [host[:port]] (default 127.0.0.1:3306)")
	f.BoolVarP(&opts.tui, "tui", "t", false, "Use a terminal viewer for HTML, CSV or MySQL")
	f.Uint16VarP(&opts.port, "port", "p", 0, "Browser port (HTML 8121, CSV 8122, Docker 8080)")
	cmd.MarkFlagsMutuallyExclusive(html, csvFile, openapi, redoc, mysql)
	cmd.MarkFlagsMutuallyExclusive("port", "tui")
	return cmd
}

func (o options) run(ctx context.Context, args []string) error {
	if o.tui && (o.format == openapi || o.format == redoc) {
		return errBrowserOnly
	}
	if o.format == mysql || (o.format == "" && len(args) > 0 && strings.HasPrefix(args[0], "mysql://")) {
		return o.database(ctx, strings.Join(args, ""))
	}
	if len(args) == 0 {
		path, err := o.pick(ctx)
		if err != nil {
			return err
		}
		return o.file(ctx, path)
	}
	return o.path(ctx, args[0])
}

func (o options) path(ctx context.Context, path string) error {
	info, err := os.Stat(path)
	if err != nil {
		return err
	}
	if info.IsDir() {
		return o.directory(ctx, path)
	}
	if !info.Mode().IsRegular() {
		return fmt.Errorf("my view: expected a regular file or directory: %s", path)
	}
	return o.file(ctx, path)
}

func (o options) directory(ctx context.Context, path string) error {
	if o.format != "" && o.format != html {
		return fmt.Errorf("my view: expected a file for --%s", o.format)
	}
	if o.tui {
		return terminal(ctx, html, filepath.Join(path, "index.html"))
	}
	return o.static(ctx, path, "")
}

var errBrowserOnly = errors.New("my view: OpenAPI requires a browser. Remove --tui")

func (o options) file(ctx context.Context, path string) error {
	if o.format == "" {
		kind, err := detect(ctx, path)
		if err != nil {
			return err
		}
		o.format = kind
	}
	if o.tui {
		return terminal(ctx, o.format, path)
	}
	switch o.format {
	case html:
		return o.static(ctx, filepath.Dir(path), filepath.Base(path))
	case csvFile:
		return o.table(ctx, path)
	default:
		return o.spec(ctx, path)
	}
}

func terminal(ctx context.Context, kind, path string) error {
	switch kind {
	case html:
		abs, err := filepath.Abs(path)
		if err != nil {
			return err
		}
		return process.Run(ctx, "w3m", abs)
	case csvFile:
		return process.Run(ctx, "csvlens", "--", path)
	default:
		return errBrowserOnly
	}
}
