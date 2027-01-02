package traefik

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"regexp"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/lsof"
	"github.com/her0e1c1/dotfiles/my/internal/command/port"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
)

func hereRoot(ctx context.Context, here bool) (string, error) {
	if !here {
		return "", nil
	}
	root, _, _, err := projectAt(ctx, ".")
	return root, err
}

func projectAt(ctx context.Context, dir string) (string, string, string, error) {
	checkout := git.CheckoutAt(ctx, dir)
	if checkout.Root == "" {
		root, err := filepath.Abs(dir)
		return root, filepath.Base(root), "", errors.Join(err, ctx.Err())
	}
	projects, err := git.ProjectsForCheckouts(ctx, []git.Checkout{checkout}, "")
	if err != nil {
		return "", "", "", err
	}
	project, ok := projects.ByPath[checkout.Root]
	if !ok {
		return "", "", "", fmt.Errorf("my traefik: cannot find worktree %q", checkout.Root)
	}
	repo := filepath.Base(project.Main)
	branch := project.Branch
	if branch == "" {
		branch = filepath.Base(checkout.Root)
		if branch == repo {
			branch = filepath.Base(filepath.Dir(checkout.Root))
		}
	} else if isDefaultBranch(ctx, checkout.Root, branch) {
		branch = ""
	}
	return checkout.Root, repo, branch, ctx.Err()
}

func isDefaultBranch(ctx context.Context, root, branch string) bool {
	name, err := git.QuietOriginDefaultBranchAt(ctx, root)
	if err != nil {
		return branch == "main" || branch == "master"
	}
	return name == branch
}

var separator = regexp.MustCompile(`[^a-zA-Z0-9]+`)

func hostname(service, branch, repo, override string) (string, error) {
	const (
		maxLabel = 63
		maxHost  = 253
		suffix   = ".localhost"
	)
	var labels []string
	if override != "" {
		labels = strings.Split(strings.TrimSuffix(strings.ToLower(override), suffix), ".")
	} else {
		if service != "" {
			labels = append(labels, service)
		}
		if branch != "" {
			labels = append(labels, branch)
		}
		labels = append(labels, repo)
	}
	for i, part := range labels {
		label := strings.Trim(separator.ReplaceAllString(part, "-"), "-")
		if label == "" || len(label) > maxLabel {
			return "", fmt.Errorf("my traefik: invalid label %q. Use --host with 1–63 characters per label", part)
		}
		labels[i] = strings.ToLower(label)
	}
	host := strings.Join(labels, ".") + suffix
	if len(host) > maxHost {
		return "", errors.New("my traefik: hostname too long, use a shorter --host")
	}
	return host, nil
}

func hostPort(ctx context.Context, screen port.Screen, number tcp.Port) (tcp.Port, error) {
	if number == 0 {
		selected, err := screen.PickPort(ctx)
		if err != nil {
			return 0, err
		}
		number = selected
	}
	fields, err := lsof.Port(ctx, number)
	if err != nil || fields == "" {
		return 0, fmt.Errorf("my traefik new: no visible TCP listener on port %s. Check lsof and the app", number)
	}
	return number, checkListener(fields, number)
}
