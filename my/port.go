package main

import (
	"context"
	"errors"
	"fmt"
	"runtime"
	"slices"
	"strconv"
	"strings"

	"github.com/spf13/cobra"
	"golang.org/x/sys/unix"
)

func parsePort(number string) (int, bool) {
	n, err := strconv.ParseUint(number, 10, 16)
	return int(n), err == nil && number[0] != '0'
}

func portListCommand() *cobra.Command {
	return &cobra.Command{
		Use:   "list [PORT]",
		Short: "List visible TCP listeners",
		Args:  cobra.MatchAll(cobra.MaximumNArgs(1), validPorts),
		RunE: func(cmd *cobra.Command, args []string) error {
			filter := "-iTCP"
			if len(args) == 1 {
				filter += ":" + args[0]
			}
			return run(cmd.Context(), "lsof", "-nP", filter, "-sTCP:LISTEN")
		},
	}
}

func portCommand() *cobra.Command {
	const openAction = "open"
	list := portListCommand()
	command := &cobra.Command{
		Use:     "port [PORT]",
		Aliases: []string{"pt"},
		Short:   "List TCP listeners or choose an action for a local port (pt)",
		Long: `Without a port, list visible TCP listeners. With a port, show the host
processes and local Docker containers publishing that TCP port on localhost.
Use fzf to open or copy the HTTP URL, enter a working directory or Compose
project, follow container logs or start a container shell.`,
		Example: "  my pt 3000\n  my pt list 3000",
		Args:    list.Args,
		RunE: func(cmd *cobra.Command, args []string) error {
			if len(args) == 0 {
				return list.RunE(cmd, args)
			}
			return choosePortAction(cmd.Context(), args[0])
		},
	}
	command.AddCommand(list, &cobra.Command{
		Use:       "pick [info|open|cd]",
		Short:     "Pick a listener in fzf, then run the action, info by default",
		Args:      cobra.MatchAll(cobra.MaximumNArgs(1), cobra.OnlyValidArgs),
		ValidArgs: []string{"info", openAction, "cd"},
		RunE: func(cmd *cobra.Command, args []string) error {
			ctx := cmd.Context()
			number, err := pickPort(ctx)
			if err != nil {
				return err
			}
			action := "info"
			if len(args) == 1 {
				action = args[0]
			}
			if action == openAction {
				return openPort(ctx, action, number)
			}
			return inspectListeners(ctx, action, number)
		},
	})
	for _, action := range []struct {
		name, short string
		run         func(ctx context.Context, action, number string) error
	}{
		{"find", "Print the first free port from PORT upward", findPort},
		{openAction, "Open the local HTTP server on PORT in the browser", openPort},
		{"info", "Show the processes that listen on PORT", inspectListeners},
		{"cd", "Change to the working directory of the listener", inspectListeners},
	} {
		command.AddCommand(&cobra.Command{
			Use:   action.name + " PORT",
			Short: action.short,
			Args:  cobra.MatchAll(cobra.ExactArgs(1), validPorts),
			RunE:  func(cmd *cobra.Command, args []string) error { return action.run(cmd.Context(), action.name, args[0]) },
		})
	}
	command.AddCommand(killPortCommand())
	return command
}

func killPortCommand() *cobra.Command {
	var force bool
	kill := &cobra.Command{
		Use:   "kill PORT",
		Short: "Signal every visible listener on PORT (default SIGTERM, configurable via port_kill_signal)",
		Args:  cobra.MatchAll(cobra.ExactArgs(1), validPorts),
		RunE: func(cmd *cobra.Command, args []string) error {
			settings, err := loadSettings()
			if err != nil {
				return err
			}
			signal := settings.PortKillSignal
			if force {
				signal = "KILL"
			}
			pids, err := listenerPIDs(cmd.Context(), args[0])
			if err != nil {
				return err
			}
			for _, pid := range pids {
				if err := run(cmd.Context(), "kill", "-"+signal, pid); err != nil {
					return err
				}
			}
			return nil
		},
	}
	kill.Flags().BoolVar(&force, "force", false, "Send SIGKILL regardless of port_kill_signal")
	return kill
}

func validPorts(_ *cobra.Command, args []string) error {
	for _, number := range args {
		if _, valid := parsePort(number); !valid {
			return fmt.Errorf("invalid TCP port %q", number)
		}
	}
	return nil
}

func portURL(number string) string {
	return "http://localhost:" + number
}

func openPort(ctx context.Context, _, number string) error {
	opener := "xdg-open"
	if hasCommand("wslview") {
		opener = "wslview"
	} else if runtime.GOOS == "darwin" {
		opener = "open"
	}
	return run(ctx, opener, portURL(number))
}

func findPort(ctx context.Context, _, number string) error {
	start, _ := parsePort(number)
	for n := start; n <= 65535; n++ {
		if err := ctx.Err(); err != nil {
			return err
		}
		fd, err := unix.Socket(unix.AF_INET, unix.SOCK_STREAM, 0)
		if err != nil {
			return err
		}
		err = unix.Bind(fd, &unix.SockaddrInet4{Port: n, Addr: [4]byte{127, 0, 0, 1}})
		if closeErr := unix.Close(fd); closeErr != nil {
			return closeErr
		}
		if errors.Is(err, unix.EADDRINUSE) || errors.Is(err, unix.EACCES) {
			continue
		}
		if err != nil {
			return err
		}
		_, err = fmt.Println(n)
		return err
	}
	return errors.New("my port: no available TCP port through 65535")
}

func pickPort(ctx context.Context) (string, error) {
	fields, err := output(ctx, "lsof", "-nP", "-iTCP", "-sTCP:LISTEN", "-Fpcn")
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
			number := field[strings.LastIndexByte(field, ':')+1:]
			if _, valid := parsePort(number); valid {
				rows = append(rows, number+" "+command+" PID "+pid)
			}
		}
	}
	slices.Sort(rows)
	rows = slices.Compact(rows)
	selected, err := fzf(ctx, rows, "\n", "--prompt", "TCP > ", "--exit-0")
	if errors.Is(err, errSelection) {
		return "", errFailed
	}
	if err != nil {
		return "", err
	}
	number, _, _ := strings.Cut(selected[0], " ")
	return number, nil
}

func listenerCWD(ctx context.Context, pid string) string {
	fields, err := output(ctx, "lsof", "-a", "-p", pid, "-d", "cwd", "-Fn0")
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

func listenerPIDs(ctx context.Context, number string) ([]string, error) {
	result, err := output(ctx, "lsof", "-nP", "-t", "-iTCP:"+number, "-sTCP:LISTEN")
	if err != nil || result == "" {
		return nil, fmt.Errorf("my port: no visible listener on TCP port %s", number)
	}
	pids := strings.Split(result, "\n")
	for _, pid := range pids {
		if _, err := strconv.ParseUint(pid, 10, 31); err != nil || pid[0] == '0' {
			return nil, fmt.Errorf("my port: invalid listener PID %q", pid)
		}
	}
	return pids, nil
}

func inspectListeners(ctx context.Context, action, number string) error {
	pids, err := listenerPIDs(ctx, number)
	if err != nil {
		return err
	}
	if action == "cd" && len(pids) > 1 {
		return fmt.Errorf("my port: multiple listeners on TCP port %s, inspect with my port info %s", number, number)
	}
	for _, pid := range pids {
		cwd := listenerCWD(ctx, pid)
		if action == "cd" {
			if cwd == "" {
				return fmt.Errorf("my port: cannot read working directory for PID %s", pid)
			}
			return changeDirectory(cwd, false)
		}
		if err := run(ctx, "ps", "-ww", "-p", pid, "-o", "pid,ppid,command"); err != nil {
			return err
		}
		if cwd == "" {
			cwd = unavailableLabel
		}
		if _, err := fmt.Println("CWD:", cwd); err != nil {
			return err
		}
	}
	return nil
}
