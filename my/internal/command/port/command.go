package port

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"slices"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/lsof"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/shell"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/system"
	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
	"github.com/samber/lo"
	"github.com/spf13/cobra"
	"golang.org/x/sys/unix"
)

func withListeners(
	command *cobra.Command, screen Screen, run func(*cobra.Command, Screen, tcp.Port) error,
) *cobra.Command {
	var port tcp.Port
	command.Args = tcp.Args(cobra.MaximumNArgs(1), &port)
	command.Flags().BoolVar(&screen.All, "all", false, "Include app and system ports")
	command.RunE = func(cmd *cobra.Command, _ []string) error {
		return run(cmd, screen, port)
	}
	return command
}

func listCommand(screen Screen) *cobra.Command {
	return withListeners(&cobra.Command{
		Use:   "list [PORT]",
		Short: "Print the rows of my port with their URL and owner",
	}, screen, func(cmd *cobra.Command, s Screen, port tcp.Port) error {
		return s.Print(cmd.Context(), cmd.OutOrStdout(), cmd.ErrOrStderr(), port)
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
	}, screen, func(cmd *cobra.Command, s Screen, port tcp.Port) error {
		return s.Show(cmd.Context(), port)
	})
	command.AddCommand(listCommand(screen), killCommand(), findCommand())
	for _, action := range []struct {
		name, short string
		run         func(ctx context.Context, port tcp.Port) error
	}{
		{"open", "Open the local HTTP server on PORT in the browser", tcp.Open},
		{"info", "Show the processes that listen on PORT", showListeners},
		{"cd", "Change to the working directory of the listener", func(ctx context.Context, port tcp.Port) error {
			return enterListenerDirectory(ctx, sh, port)
		}},
	} {
		var port tcp.Port
		command.AddCommand(&cobra.Command{
			Use:   action.name + " [PORT]",
			Short: action.short + " (pick in fzf without PORT)",
			Args:  tcp.Args(cobra.MaximumNArgs(1), &port),
			RunE:  withPort(pick, &port, action.run),
		})
	}
	return shell.WithDirectoryOutput(command, "cd")
}

func findCommand() *cobra.Command {
	var start tcp.Port
	return &cobra.Command{
		Use:   "find PORT",
		Short: "Print the first free port from PORT upward",
		Args:  tcp.Args(cobra.ExactArgs(1), &start),
		RunE:  func(cmd *cobra.Command, _ []string) error { return findPort(cmd.Context(), start) },
	}
}

func killCommand() *cobra.Command {
	var port tcp.Port
	var force bool
	kill := &cobra.Command{
		Use:   "kill PORT",
		Short: "Send SIGTERM to every visible listener on PORT",
		Args:  tcp.Args(cobra.ExactArgs(1), &port),
		RunE: func(cmd *cobra.Command, _ []string) error {
			signal := "TERM"
			if force {
				signal = "KILL"
			}
			pids, err := lsof.PIDs(cmd.Context(), port)
			if err != nil {
				return err
			}
			for _, pid := range pids {
				if err := system.Kill(cmd.Context(), signal, pid); err != nil {
					return err
				}
			}
			return nil
		},
	}
	kill.Flags().BoolVar(&force, "force", false, "Send SIGKILL instead")
	return kill
}

func findPort(ctx context.Context, start tcp.Port) error {
	for n := int(start); n <= 65535; n++ {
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

func withPort(
	pick fzf.Picker, port *tcp.Port, action func(context.Context, tcp.Port) error,
) func(*cobra.Command, []string) error {
	return func(cmd *cobra.Command, _ []string) error {
		ctx := cmd.Context()
		if *port != 0 {
			return action(ctx, *port)
		}
		picked, err := Pick(ctx, pick)
		if err != nil {
			return err
		}
		return action(ctx, picked)
	}
}

func Pick(ctx context.Context, pick fzf.Picker) (tcp.Port, error) {
	items, err := lsof.Listeners(ctx, process.Output)
	if err != nil {
		return 0, err
	}
	slices.SortFunc(items, lsof.Listener.Compare)
	items = slices.Compact(items)
	rows := lo.Map(items, func(l lsof.Listener, _ int) string {
		return l.Port.String() + " " + l.Command + " PID " + l.PID
	})
	menu := fzf.Plain("TCP", "choose")
	menu.ExitOnEmpty = true
	index, err := pick.Index(ctx, rows, menu)
	if errors.Is(err, fzf.ErrSelection) {
		return 0, process.ErrFailed
	}
	if err != nil {
		return 0, err
	}
	return items[index].Port, nil
}

func showListeners(ctx context.Context, port tcp.Port) error {
	pids, err := lsof.PIDs(ctx, port)
	if err != nil {
		return err
	}
	for _, pid := range pids {
		cwd := lsof.CWD(ctx, pid)
		if err := system.ShowProcess(ctx, pid); err != nil {
			return err
		}
		if _, err := fmt.Println("CWD:", cmp.Or(cwd, cli.UnavailableLabel)); err != nil {
			return err
		}
	}
	return nil
}

func enterListenerDirectory(ctx context.Context, sh shell.Shell, port tcp.Port) error {
	pids, err := lsof.PIDs(ctx, port)
	if err != nil {
		return err
	}
	if len(pids) > 1 {
		return fmt.Errorf("my port: multiple listeners on TCP port %s, inspect with my port info %s", port, port)
	}
	cwd := lsof.CWD(ctx, pids[0])
	if cwd == "" {
		return fmt.Errorf("my port: cannot read working directory for PID %s", pids[0])
	}
	return sh.ChangeDirectory(ctx, cwd)
}
