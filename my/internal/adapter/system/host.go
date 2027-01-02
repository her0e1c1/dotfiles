package system

import (
	"context"
	"fmt"
	"os"
	"runtime"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

func Kernel(ctx context.Context) (string, error) { return process.QuietOutput(ctx, "uname", "-r") }

func DiskFree(ctx context.Context) string {
	disk, err := process.QuietOutput(ctx, "df", "-Ph", ".")
	const available = 3
	if _, line, ok := strings.Cut(disk, "\n"); ok && err == nil {
		if columns := strings.Fields(line); len(columns) > available {
			return columns[available]
		}
	}
	return ""
}

func memorySize(ctx context.Context) string {
	size, err := process.QuietOutput(ctx, "sysctl", "-n", "hw.memsize")
	if err != nil {
		return ""
	}
	return size
}

func Memory(ctx context.Context) string {
	const gib = 1 << 30
	if runtime.GOOS == "darwin" {
		if bytes, err := strconv.ParseUint(memorySize(ctx), 10, 64); err == nil {
			return fmt.Sprintf("%.1f GiB", float64(bytes)/gib)
		}
	} else if data, err := os.ReadFile("/proc/meminfo"); err == nil {
		var kb uint64
		if _, err := fmt.Sscanf(string(data), "MemTotal: %d kB", &kb); err == nil {
			const kib = 1024
			return fmt.Sprintf("%.1f GiB", float64(kb)*kib/gib)
		}
	}
	return ""
}

func ListDirectory(ctx context.Context) error { return process.Run(ctx, "ls") }
