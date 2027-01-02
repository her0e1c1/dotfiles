package diagnostics

import (
	"context"
	"fmt"
	"os"
	"runtime"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/process"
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
	data["kernel"] = currentContext(ctx, "uname", "-r")
	data["memory"] = memory(ctx)
	data["disk_free"] = cli.UnavailableLabel
	disk, err := process.QuietOutput(ctx, "df", "-Ph", ".")
	const available = 3
	if _, line, ok := strings.Cut(disk, "\n"); ok && err == nil {
		if columns := strings.Fields(line); len(columns) > available {
			data["disk_free"] = columns[available]
		}
	}
	return data
}

func memory(ctx context.Context) string {
	const gib = 1 << 30
	if runtime.GOOS == "darwin" {
		if bytes, err := strconv.ParseUint(currentContext(ctx, "sysctl", "-n", "hw.memsize"), 10, 64); err == nil {
			return fmt.Sprintf("%.1f GiB", float64(bytes)/gib)
		}
	} else if data, err := os.ReadFile("/proc/meminfo"); err == nil {
		var kb uint64
		if _, err := fmt.Sscanf(string(data), "MemTotal: %d kB", &kb); err == nil {
			const kib = 1024
			return fmt.Sprintf("%.1f GiB", float64(kb)*kib/gib)
		}
	}
	return cli.UnavailableLabel
}

func gitInfo(ctx context.Context) fields {
	data := fields{
		"worktree": gitContext(ctx),
		"user.name": currentContext(ctx, "git", "config", "--get",
			"user.name"),
		"user.email": currentContext(ctx, "git", "config", "--get",
			"user.email"),
	}
	status, err := process.QuietOutput(ctx, "git", "--no-optional-locks", "status", "--branch", "--porcelain=v1",
		"--untracked-files=normal", "--ignore-submodules=none")
	if err != nil {
		return data
	}
	branch, _, _ := strings.Cut(status, "\n")
	data["branch"] = strings.TrimPrefix(branch, "## ")
	data["changes"] = strconv.Itoa(strings.Count(status, "\n"))
	data["commit"] = currentContext(ctx, "git", "log", "-1", "--no-show-signature", "--format=%h %s")
	return data
}
