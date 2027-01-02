package proxy

import (
	"context"
	"errors"
	"net"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
	"github.com/spf13/cobra"
)

const defaultPort tcp.Port = 9999

type options struct {
	pick    fzf.Picker
	port    tcp.Port
	system  bool
	service string
}

func Command(pick fzf.Picker) *cobra.Command {
	var opts options
	opts.pick, opts.port = pick, defaultPort
	cmd := &cobra.Command{
		Use:     "proxy [HOST] [-- COMMAND [ARG ...]]",
		Aliases: []string{"px"},
		Short:   "Open a local SOCKS5 proxy over SSH or run one command through it",
		Long: `Open an SSH tunnel on 127.0.0.1. Omit HOST to pick a literal Host from
~/.ssh/config with fzf. The tunnel stays open until Ctrl-C or SSH disconnects.

After --, run a local command and close the tunnel when it exits. Only that
command and its children get the SOCKS5 proxy variables. It sets HTTP_PROXY,
HTTPS_PROXY and ALL_PROXY and clears NO_PROXY, in uppercase and lowercase.
The client must support socks5h:// URLs. Use -- bash for a temporary shell.

On macOS, --system uses sudo to set the service's SOCKS proxy once SSH is
ready. Use it without a command. Each user can run one system tunnel per
service. On exit it restores the previous settings unless you changed them.`,
		Example: `  my proxy
  my proxy bastion --port 1080
  my proxy bastion -- curl https://internal.example.com
  my proxy bastion -- my info ip global
  my proxy bastion -- bash
  my proxy bastion --system --service Wi-Fi`,
		Args: opts.validate,
		RunE: opts.run,
	}
	cmd.Flags().Var(tcp.Flag{Port: &opts.port}, "port", "Local TCP port (automatic with a command unless specified)")
	cmd.Flags().BoolVar(&opts.system, "system", false, "Temporarily set the macOS SOCKS proxy")
	cmd.Flags().StringVar(&opts.service, "service", "Wi-Fi", "macOS network service for --system")
	return cmd
}

func (opts *options) validate(cmd *cobra.Command, args []string) error {
	if cmd.Flags().Changed("service") && (!opts.system || strings.TrimSpace(opts.service) == "") {
		return errors.New("--service requires --system and a nonempty service name")
	}
	if dash := cmd.ArgsLenAtDash(); dash >= 0 {
		if opts.system {
			return errors.New("--system cannot be used with a command")
		}
		if dash == len(args) || args[dash] == "" {
			return errors.New("expected a command after --")
		}
		args = args[:dash]
	}
	if len(args) > 1 || slices.Contains(args, "") {
		return errors.New("expected one SSH host. Put -- before a local command")
	}
	return nil
}

func (opts *options) run(cmd *cobra.Command, args []string) error {
	ctx := cmd.Context()
	if opts.system && !process.HasCommand("networksetup") {
		return errors.New("my proxy: --system requires macOS networksetup")
	}
	var child []string
	if dash := cmd.ArgsLenAtDash(); dash >= 0 {
		child, args = args[dash:], args[:dash]
	}
	var host string
	if len(args) == 0 {
		selected, err := pickHost(ctx, opts.pick)
		if err != nil {
			return err
		}
		host = selected
	} else {
		host = args[0]
	}
	if opts.system {
		return opts.systemTunnel(ctx, host)
	}
	if len(child) > 0 && !cmd.Flags().Changed("port") {
		port, err := freePort(ctx)
		if err != nil {
			return err
		}
		opts.port = port
	}
	return opts.tunnel(ctx, host, child)
}

func freePort(ctx context.Context) (tcp.Port, error) {
	var config net.ListenConfig
	listener, err := config.Listen(ctx, "tcp4", "127.0.0.1:0")
	if err != nil {
		return 0, err
	}
	_, number, splitErr := net.SplitHostPort(listener.Addr().String())
	port, parseErr := tcp.ParsePort(number)
	return port, errors.Join(splitErr, parseErr, listener.Close())
}
