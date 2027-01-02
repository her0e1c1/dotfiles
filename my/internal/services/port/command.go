package port

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"slices"
	"strconv"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/her0e1c1/dotfiles/my/internal/shell"
	"github.com/her0e1c1/dotfiles/my/internal/tcp"
	"github.com/spf13/cobra"
	"golang.org/x/sys/unix"
)

func withListeners(
	command *cobra.Command, screen Screen, run func(*cobra.Command, Screen, string) error,
) *cobra.Command {
	command.Args = cobra.MatchAll(cobra.MaximumNArgs(1), tcp.ValidPorts)
	command.Flags().BoolVarP(&screen.All, "all", "a", false, "Include app and system ports")
	command.RunE = func(cmd *cobra.Command, args []string) error {
		return run(cmd, screen, strings.Join(args, ""))
	}
	return command
}

func listCommand(screen Screen) *cobra.Command {
	return withListeners(&cobra.Command{
		Use:   "list [PORT]",
		Short: "Print the rows of my port with their URL and owner",
	}, screen, func(cmd *cobra.Command, s Screen, number string) error {
		return s.Print(cmd.Context(), cmd.OutOrStdout(), cmd.ErrOrStderr(), number)
	})
}

func Command(screen Screen) *cobra.Command {
	pick, sh := screen.Pick, screen.Shell
	command := withListeners(&cobra.Command{
		Use:     "port [PORT]",
		Aliases: []string{"p", "pt"},
		Short:   "Open or stop what listens on local ports",
		Long: `Show local Docker containers, Traefik routes and host processes in one fzf
screen. Containers and routes come first, then servers running in a Git
repository, then everything else. Ports of apps in /Applications and of
processes running in / are hidden; --all shows them. With PORT, show only that
port.

  Enter   open the URL in the browser
  Ctrl-K  send SIGTERM to the process or stop the container, then reload
  Ctrl-V  follow container logs
  Ctrl-S  start a container shell
  Ctrl-D  change to the working directory or Compose project
  Ctrl-Y  copy the URL

Tab selects several rows to open, copy or stop. List prints the same rows
with their URL and owner and takes the same PORT and --all.`,
		Example: "  my port\n  my port 3000\n  my port list\n  my port list --all",
	}, screen, func(cmd *cobra.Command, s Screen, number string) error {
		return s.Show(cmd.Context(), number)
	})
	command.AddCommand(listCommand(screen), killCommand(), &cobra.Command{
		Use:   "find PORT",
		Short: "Print the first free port from PORT upward",
		Args:  cobra.MatchAll(cobra.ExactArgs(1), tcp.ValidPorts),
		RunE:  func(cmd *cobra.Command, args []string) error { return findPort(cmd.Context(), args[0]) },
	})
	for _, action := range []struct {
		name, short string
		run         func(ctx context.Context, number string) error
	}{
		{"open", "Open the local HTTP server on PORT in the browser", tcp.Open},
		{"info", "Show the processes that listen on PORT", showListeners},
		{"cd", "Change to the working directory of the listener", func(ctx context.Context, number string) error {
			return enterListenerDirectory(ctx, sh, number)
		}},
	} {
		command.AddCommand(&cobra.Command{
			Use:   action.name + " [PORT]",
			Short: action.short + " (pick in fzf without PORT)",
			Args:  cobra.MatchAll(cobra.MaximumNArgs(1), tcp.ValidPorts),
			RunE:  withPort(pick, action.run),
		})
	}
	return shell.WithDirectoryOutput(command, "cd")
}

func killCommand() *cobra.Command {
	var force bool
	kill := &cobra.Command{
		Use:   "kill PORT",
		Short: "Send SIGTERM to every visible listener on PORT",
		Args:  cobra.MatchAll(cobra.ExactArgs(1), tcp.ValidPorts),
		RunE: func(cmd *cobra.Command, args []string) error {
			signal := "TERM"
			if force {
				signal = "KILL"
			}
			pids, err := listenerPIDs(cmd.Context(), args[0])
			if err != nil {
				return err
			}
			for _, pid := range pids {
				if err := process.Run(cmd.Context(), "kill", "-"+signal, pid); err != nil {
					return err
				}
			}
			return nil
		},
	}
	kill.Flags().BoolVar(&force, "force", false, "Send SIGKILL instead")
	return kill
}

func findPort(ctx context.Context, number string) error {
	start, _ := tcp.ParsePort(number)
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

func withPort(pick picker.Picker, action func(context.Context, string) error) func(*cobra.Command, []string) error {
	return func(cmd *cobra.Command, args []string) error {
		ctx := cmd.Context()
		if len(args) == 1 {
			return action(ctx, args[0])
		}
		number, err := Pick(ctx, pick)
		if err != nil {
			return err
		}
		return action(ctx, number)
	}
}

type Listener struct {
	Number, Command, PID string
}

func listeners(ctx context.Context, read func(context.Context, string, ...string) (string, error)) ([]Listener, error) {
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
			number := field[strings.LastIndexByte(field, ':')+1:]
			if _, valid := tcp.ParsePort(number); valid {
				rows = append(rows, Listener{Number: number, Command: command, PID: pid})
			}
		}
	}
	return rows, nil
}

func Pick(ctx context.Context, pick picker.Picker) (string, error) {
	items, err := listeners(ctx, process.Output)
	if err != nil {
		return "", err
	}
	var rows []string
	for _, l := range items {
		rows = append(rows, l.Number+" "+l.Command+" PID "+l.PID)
	}
	slices.Sort(rows)
	rows = slices.Compact(rows)
	menu := picker.Plain("TCP", "choose")
	menu.ExitOnEmpty = true
	selected, err := pick.One(ctx, rows, menu)
	if errors.Is(err, picker.ErrSelection) {
		return "", process.ErrFailed
	}
	if err != nil {
		return "", err
	}
	number, _, _ := strings.Cut(selected, " ")
	return number, nil
}

func listenerCWD(ctx context.Context, pid string) string {
	fields, err := process.Output(ctx, "lsof", "-a", "-p", pid, "-d", "cwd", "-Fn0")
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
	result, err := process.Output(ctx, "lsof", "-nP", "-t", "-iTCP:"+number, "-sTCP:LISTEN")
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

func showListeners(ctx context.Context, number string) error {
	pids, err := listenerPIDs(ctx, number)
	if err != nil {
		return err
	}
	for _, pid := range pids {
		cwd := listenerCWD(ctx, pid)
		if err := process.Run(ctx, "ps", "-ww", "-p", pid, "-o", "pid,ppid,command"); err != nil {
			return err
		}
		if _, err := fmt.Println("CWD:", cmp.Or(cwd, cli.UnavailableLabel)); err != nil {
			return err
		}
	}
	return nil
}

func enterListenerDirectory(ctx context.Context, sh shell.Shell, number string) error {
	pids, err := listenerPIDs(ctx, number)
	if err != nil {
		return err
	}
	if len(pids) > 1 {
		return fmt.Errorf("my port: multiple listeners on TCP port %s, inspect with my port info %s", number, number)
	}
	cwd := listenerCWD(ctx, pids[0])
	if cwd == "" {
		return fmt.Errorf("my port: cannot read working directory for PID %s", pids[0])
	}
	return sh.ChangeDirectory(ctx, cwd)
}
