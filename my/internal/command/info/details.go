package info

import (
	"cmp"
	"context"
	"os"
	"runtime"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/git"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/system"
	"github.com/her0e1c1/dotfiles/my/internal/cli"
)

func hostInfo() fields {
	host, err := os.Hostname()
	if err != nil {
		host = cli.UnavailableLabel
	}
	return fields{"host": host, "os": runtime.GOOS, "arch": runtime.GOARCH}
}

func systemInfo(ctx context.Context) fields {
	data := hostInfo()
	data["cpus"] = strconv.Itoa(runtime.NumCPU())
	data["kernel"] = contextValue(system.Kernel(ctx))
	data["memory"] = cmp.Or(system.Memory(ctx), cli.UnavailableLabel)
	data["disk_free"] = cmp.Or(system.DiskFree(ctx), cli.UnavailableLabel)
	return data
}

func gitInfo(ctx context.Context) fields {
	data := fields{
		"worktree":   gitContext(ctx),
		"user.name":  contextValue(git.Config(ctx, "user.name")),
		"user.email": contextValue(git.Config(ctx, "user.email")),
	}
	status, err := git.BranchStatus(ctx)
	if err != nil {
		return data
	}
	branch, _, _ := strings.Cut(status, "\n")
	data["branch"] = strings.TrimPrefix(branch, "## ")
	data["changes"] = strconv.Itoa(strings.Count(status, "\n"))
	data["commit"] = contextValue(git.LastCommit(ctx))
	return data
}
