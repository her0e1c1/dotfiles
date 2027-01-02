package lsof

import (
	"cmp"
	"context"
	"fmt"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
)

type Listener struct {
	Port         tcp.Port
	Command, PID string
}

func (l Listener) Compare(other Listener) int {
	return cmp.Or(cmp.Compare(l.Port, other.Port), cmp.Compare(l.Command, other.Command), cmp.Compare(l.PID, other.PID))
}

func Listeners(ctx context.Context, read func(context.Context, string, ...string) (string, error)) ([]Listener, error) {
	fields, err := read(ctx, "lsof", "-nP", "-iTCP", "-sTCP:LISTEN", "-Fpcn")
	if err != nil {
		return nil, err
	}
	var rows []Listener
	var pid, command string
	for field := range strings.SplitSeq(fields, "\n") {
		if field == "" {
			continue
		}
		switch field[0] {
		case 'p':
			pid = field[1:]
		case 'c':
			command = field[1:]
		case 'n':
			if port, err := tcp.ParsePort(field[strings.LastIndexByte(field, ':')+1:]); err == nil {
				rows = append(rows, Listener{Port: port, Command: command, PID: pid})
			}
		}
	}
	return rows, nil
}

func CWD(ctx context.Context, pid string) string {
	fields, err := process.Output(ctx, "lsof", "-a", "-p", pid, "-d", "cwd", "-Fpn0")
	if err != nil {
		return ""
	}
	return Paths(fields)[pid]
}

func PIDs(ctx context.Context, port tcp.Port) ([]string, error) {
	result, err := process.Output(ctx, "lsof", "-nP", "-t", "-iTCP:"+port.String(), "-sTCP:LISTEN")
	if err != nil || result == "" {
		return nil, fmt.Errorf("my port: no visible listener on TCP port %s", port)
	}
	pids := strings.Split(result, "\n")
	for _, pid := range pids {
		if _, err := strconv.ParseUint(pid, 10, 31); err != nil || pid[0] == '0' {
			return nil, fmt.Errorf("my port: invalid listener PID %q", pid)
		}
	}
	return pids, nil
}

func Port(ctx context.Context, port tcp.Port) (string, error) {
	return process.QuietOutput(ctx, "lsof", "-nP", "-iTCP:"+port.String(), "-sTCP:LISTEN", "-Fn")
}

func Group(ctx context.Context, pid int) (string, error) {
	return process.QuietOutput(ctx, "lsof", "-nP", "-a", "-g", strconv.Itoa(pid), "-iTCP", "-sTCP:LISTEN", "-Fn")
}

func Directories(ctx context.Context, joined string) (string, error) {
	return process.QuietOutput(ctx, "lsof", "-a", "-p", joined, "-d", "cwd", "-Fpn0")
}

func Paths(data string) map[string]string {
	paths := make(map[string]string)
	var pid string
	for field := range strings.SplitSeq(data, "\x00") {
		field = strings.TrimPrefix(field, "\n")
		if strings.HasPrefix(field, "p") {
			pid = field[1:]
		}
		if strings.HasPrefix(field, "n/") {
			paths[pid] = field[1:]
		}
	}
	return paths
}

func PartialPaths(ctx context.Context, joined string) map[string]string {
	data, err := Directories(ctx, joined)
	if err != nil && data == "" {
		return nil
	}
	return Paths(data)
}
