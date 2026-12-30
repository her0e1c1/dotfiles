package view

import (
	"context"
	"errors"
	"os/exec"
	"path/filepath"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/process"
)

func detect(ctx context.Context, path string) (string, error) {
	switch strings.ToLower(filepath.Ext(path)) {
	case ".htm", ".html":
		return html, nil
	case ".csv":
		return csvFile, nil
	case ".yaml", ".yml", ".json":
		specs, err := matches(ctx, "--files-with-matches", specPattern, "--", path)
		if err != nil {
			return "", err
		}
		if len(specs) > 0 {
			return openapi, nil
		}
		return "", errors.New("my view: no OpenAPI version found. Use --openapi to force Swagger UI")
	default:
		return "", errors.New("my view: unknown file type. Use --html, --csv, --openapi or --redoc")
	}
}

func (o options) pick(ctx context.Context) (string, error) {
	paths, err := o.candidates(ctx)
	if err != nil {
		return "", err
	}
	switch len(paths) {
	case 0:
		return "", errors.New("my view: no matching files. Pass a path or use --mysql")
	case 1:
		return paths[0], nil
	default:
		selected, err := fzf.PickIndices(ctx, paths, "View", nil, "--no-multi")
		if err != nil {
			return "", err
		}
		return paths[selected[0]], nil
	}
}

func (o options) candidates(ctx context.Context) ([]string, error) {
	glob := map[string]string{"": "*.{htm,html,csv}", html: "*.{htm,html}", csvFile: "*.csv"}[o.format]
	var paths []string
	if glob != "" {
		files, err := matches(ctx, "--files", "--iglob", glob)
		if err != nil {
			return nil, err
		}
		paths = files
	}
	if o.tui || o.format == html || o.format == csvFile {
		return paths, nil
	}
	specs, err := matches(ctx, "--files-with-matches", "--iglob", "*.{json,yaml,yml}", specPattern, ".")
	if err != nil {
		return nil, err
	}
	for _, spec := range specs {
		paths = append(paths, filepath.Clean(spec))
	}
	return paths, nil
}

const specPattern = `(^\s*|[,{]\s*)["']?(openapi|swagger)["']?\s*:\s*["']?[23]\.`

func matches(ctx context.Context, args ...string) ([]string, error) {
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
