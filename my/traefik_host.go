package main

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"regexp"
	"strings"
)

func traefikProject(ctx context.Context, dir string) (string, string, string, error) {
	checkout := checkoutAt(ctx, dir)
	if checkout.root == "" {
		root, err := filepath.Abs(dir)
		return root, filepath.Base(root), "", errors.Join(err, ctx.Err())
	}
	projects, err := projectsForCheckouts(ctx, []gitCheckout{checkout}, "")
	if err != nil {
		return "", "", "", err
	}
	project, ok := projects.byPath[checkout.root]
	if !ok {
		return "", "", "", fmt.Errorf("my traefik: cannot find worktree %q", checkout.root)
	}
	repo := filepath.Base(project.main)
	branch := project.branch
	if branch == "" {
		branch = filepath.Base(checkout.root)
		if branch == repo {
			branch = filepath.Base(filepath.Dir(checkout.root))
		}
	} else if traefikDefaultBranch(ctx, checkout.root, branch) {
		branch = ""
	}
	return checkout.root, repo, branch, ctx.Err()
}

func traefikDefaultBranch(ctx context.Context, root, branch string) bool {
	ref, err := quietOutput(ctx, "git", "-C", root, "symbolic-ref", "refs/remotes/origin/HEAD")
	if err != nil {
		return branch == "main" || branch == "master"
	}
	return ref == "refs/remotes/origin/"+branch
}

var traefikSeparator = regexp.MustCompile(`[^a-zA-Z0-9]+`)

func traefikHost(service, branch, repo, override string) (string, error) {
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
		label := strings.Trim(traefikSeparator.ReplaceAllString(part, "-"), "-")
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
