package main

import (
	"errors"
	"fmt"
	"os"
	"os/exec"
	"runtime"
	"slices"
	"strconv"
	"strings"

	"golang.org/x/sys/unix"
)

const portUsage = "Usage: my {port|pt} [list [PORT] | {find|open|info|cd|kill} PORT | pick [info|open|cd]]"

func parsePort(number string) (int, bool) {
	n, err := strconv.ParseUint(number, 10, 16)
	return int(n), err == nil && number[0] != '0'
}

func port(args []string) error {
	if len(args) == 0 || (len(args) == 1 && args[0] == "list") {
		return run("lsof", "-nP", "-iTCP", "-sTCP:LISTEN")
	}
	if args[0] == "pick" {
		action := "info"
		if len(args) == 2 {
			action = args[1]
		}
		if len(args) > 2 || (action != "info" && action != "cd" && action != "open") {
			return usage(portUsage)
		}
		selected, err := pickPort()
		if err != nil {
			return err
		}
		args = []string{action, selected}
	}
	if len(args) != 2 {
		return usage(portUsage)
	}
	action, number := args[0], args[1]
	n, valid := parsePort(number)
	if !valid {
		return usage(portUsage)
	}
	switch action {
	case "list":
		return run("lsof", "-nP", "-iTCP:"+number, "-sTCP:LISTEN")
	case "find":
		return findPort(n)
	case "open":
		opener := "xdg-open"
		if hasCommand("wslview") {
			opener = "wslview"
		} else if runtime.GOOS == "darwin" {
			opener = "open"
		}
		return run(opener, "http://localhost:"+number)
	case "kill", "info", "cd":
		return inspectListeners(action, number)
	default:
		return usage(portUsage)
	}
}

func findPort(start int) error {
	// Probe with bind alone. net.Listen would enable address reuse and accept connections.
	for n := start; n <= 65535; n++ {
		fd, err := unix.Socket(unix.AF_INET, unix.SOCK_STREAM, 0)
		if err != nil {
			return err
		}
		err = unix.Bind(fd, &unix.SockaddrInet4{Port: n, Addr: [4]byte{127, 0, 0, 1}})
		unix.Close(fd)
		if err == unix.EADDRINUSE || err == unix.EACCES {
			continue
		}
		if err != nil {
			return err
		}
		fmt.Println(n)
		return nil
	}
	return errors.New("my port: no available TCP port through 65535")
}

func pickPort() (string, error) {
	fields, err := output("lsof", "-nP", "-iTCP", "-sTCP:LISTEN", "-Fpcn")
	if err != nil {
		return "", err
	}
	var rows []string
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
			// Use the final colon so IPv6 addresses work too.
			number := field[strings.LastIndexByte(field, ':')+1:]
			if _, valid := parsePort(number); valid {
				rows = append(rows, number+" "+command+" PID "+pid)
			}
		}
	}
	slices.Sort(rows)
	rows = slices.Compact(rows)
	picker := exec.Command("fzf", "--prompt", "TCP > ", "--exit-0")
	picker.Stdin = strings.NewReader(strings.Join(rows, "\n"))
	picker.Stderr = os.Stderr
	out, err := picker.Output()
	if err != nil {
		return "", err
	}
	selected := strings.TrimSuffix(string(out), "\n")
	if !slices.Contains(rows, selected) {
		return "", errFailed
	}
	number, _, _ := strings.Cut(selected, " ")
	return number, nil
}

func listenerCWD(pid string) string {
	// NUL-delimited fields preserve spaces and newlines in the working directory.
	fields, err := output("lsof", "-a", "-p", pid, "-d", "cwd", "-Fn0")
	if err != nil {
		return ""
	}
	for field := range strings.SplitSeq(fields, "\x00") {
		if strings.HasPrefix(field, "n/") {
			return field[1:]
		}
	}
	return ""
}

func inspectListeners(action, number string) error {
	result, err := output("lsof", "-nP", "-t", "-iTCP:"+number, "-sTCP:LISTEN")
	if err != nil || result == "" {
		return fmt.Errorf("my port: no visible listener on TCP port %s", number)
	}
	pids := strings.Split(result, "\n")
	if action == "cd" && len(pids) > 1 {
		return fmt.Errorf("my port: multiple listeners on TCP port %s, inspect with my port info %s", number, number)
	}
	// Check every PID before signaling any. Zero or a negative PID could target a group.
	for _, pid := range pids {
		if _, err := strconv.ParseUint(pid, 10, 31); err != nil || pid[0] == '0' {
			return fmt.Errorf("my port: invalid listener PID %q", pid)
		}
	}
	for _, pid := range pids {
		if action == "kill" {
			if err := run("kill", "-9", pid); err != nil {
				return err
			}
			continue
		}
		cwd := listenerCWD(pid)
		if action == "cd" {
			if cwd == "" {
				return fmt.Errorf("my port: cannot read working directory for PID %s", pid)
			}
			return shellAction("cd", cwd)
		}
		if err := run("ps", "-ww", "-p", pid, "-o", "pid,ppid,command"); err != nil {
			return err
		}
		if cwd == "" {
			cwd = "unavailable"
		}
		fmt.Println("CWD:", cwd)
	}
	return nil
}
