package traefik

import (
	"context"
	"errors"
	"fmt"
	"os"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/docker"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/traefik"
	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/command/port"
	"github.com/her0e1c1/dotfiles/my/internal/util/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/util/list"
	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
	"github.com/spf13/cobra"
)

type actionName string

const (
	removeAction actionName = "rm"
	copyAction   actionName = "copy"
	openAction   actionName = "open"
)

const (
	hostKind   = "host"
	dockerKind = "docker"
)

type controller struct {
	docker.Target
}

type options struct {
	screen          port.Screen
	here            bool
	host, container string
	port            tcp.Port
}

func Command(screen port.Screen) *cobra.Command {
	var opts options
	opts.screen = screen
	cmd := &cobra.Command{
		Use:   "traefik [QUERY]",
		Short: "Route local HTTP apps and Docker containers to worktree URLs",
		Long: `Pick a registered URL in fzf. Enter opens it, Ctrl-Y copies it.
Search by host, port or container name. Use --here for this worktree.

Run, new and docker start Traefik in local Docker on 127.0.0.1:8888 if needed.
URLs use [service.][branch.]repo.localhost with the shared Traefik port.
Omit the default branch. Detached worktrees use their directory (e.g. pr-123).
Outside Git use the directory name. Use --host demo to choose demo.localhost.

Docker connects selected containers to the shared traefik network. Existing
connections stay in place. Traefik ignores routing labels. Host apps must
be reachable from Docker via host.docker.internal. Use doctor to check.
Run removes its route when the command finishes. New and docker keep
routes in ~/.config/my/traefik until rm or stop, even if the app exits.`,
		Example: `  my traefik run -- npm run dev
  my traefik run -- npm run dev -- --host 127.0.0.1
  my traefik run api -- go run ./cmd/api
  my traefik new storybook 6006
  my traefik docker api --container shop-api --port 8080
  my traefik --here`,
		Args: cobra.MaximumNArgs(1),
		RunE: opts.choosing(openAction),
	}
	opts.addHere(cmd)
	cmd.AddCommand(proxyCommands()...)
	cmd.AddCommand(opts.routeCommands()...)
	cmd.AddCommand(opts.registrationCommands()...)
	return cmd
}

func proxyCommands() []*cobra.Command {
	var number tcp.Port
	return []*cobra.Command{
		{
			Use: "start [PORT]", Short: "Start Traefik or show its existing port (default 8888)",
			Args: tcp.Args(cobra.MaximumNArgs(1), &number),
			RunE: controlled(func(ctx context.Context, t controller, _ []string) error {
				return t.start(ctx, number)
			}),
		},
		{
			Use: "stop", Short: "Stop Traefik, remove routes and undo network connections made by my", Args: cobra.NoArgs,
			RunE: controlled(func(ctx context.Context, t controller, _ []string) error { return t.stop(ctx) }),
		},
		{
			Use: "status", Short: "Show the actual HTTP port and route count", Args: cobra.NoArgs,
			RunE: controlled(func(ctx context.Context, t controller, _ []string) error { return t.status(ctx) }),
		},
	}
}

func (o *options) routeCommands() []*cobra.Command {
	return []*cobra.Command{
		{
			Use: "logs", Short: "Follow the Traefik container logs", Args: cobra.NoArgs,
			RunE: o.showing(func(ctx context.Context, i traefik.Instance, _ []route) error {
				return docker.Logs(ctx, i.ID, "", true)
			}),
		},
		o.addHere(&cobra.Command{
			Use: "doctor", Short: "Check Docker and send an HTTP HEAD request through each route", Args: cobra.NoArgs,
			RunE: o.showing(doctor),
		}),
		o.addHere(&cobra.Command{
			Use: cli.ListAction + " [QUERY]", Short: "Print registered URLs and their targets", Args: cobra.MaximumNArgs(1),
			RunE: o.showing(func(_ context.Context, i traefik.Instance, routes []route) error {
				return list.Write(os.Stdout, routeTable{i, routes})
			}),
		}),
		o.addHere(&cobra.Command{
			Use: "open [QUERY]", Short: "Open a registered URL in the browser", Args: cobra.MaximumNArgs(1),
			RunE: o.choosing(openAction),
		}),
		o.addHere(&cobra.Command{
			Use: "copy [QUERY]", Short: "Copy a registered URL", Args: cobra.MaximumNArgs(1),
			RunE: o.choosing(copyAction),
		}),
		o.addHere(&cobra.Command{
			Use: "rm [QUERY]", Short: "Remove routes without stopping their apps" + fzf.MultiSelectHelp,
			Args: cobra.MaximumNArgs(1), RunE: o.choosing(removeAction),
		}),
	}
}

func controlled(run func(ctx context.Context, t controller, args []string) error) func(*cobra.Command, []string) error {
	return func(cmd *cobra.Command, args []string) error {
		t, err := localController(cmd.Context())
		if err != nil {
			return err
		}
		return run(cmd.Context(), t, args)
	}
}

func (o *options) showing(
	show func(ctx context.Context, i traefik.Instance, routes []route) error,
) func(*cobra.Command, []string) error {
	return controlled(func(ctx context.Context, t controller, args []string) error {
		instance, routes, err := o.routes(ctx, t, strings.Join(args, ""), false)
		if err != nil {
			return err
		}
		return show(ctx, instance, routes)
	})
}

func (o *options) choosing(action actionName) func(*cobra.Command, []string) error {
	return controlled(func(ctx context.Context, t controller, args []string) error {
		return o.choose(ctx, t, action, strings.Join(args, ""))
	})
}

func (o *options) addHere(cmd *cobra.Command) *cobra.Command {
	cmd.Flags().BoolVar(&o.here, "here", false, "Limit results to the current worktree or project")
	return cmd
}

func (o *options) registrationCommands() []*cobra.Command {
	app := &cobra.Command{
		Use:   "run [SERVICE] -- COMMAND [ARG ...]",
		Short: "Route a command's listening port until it exits (wait up to 60s for startup)",
		Example: `  my traefik run -- npm run dev -- --host 127.0.0.1
  my traefik run api --port 8080 -- go run ./cmd/api`,
		Args: func(cmd *cobra.Command, args []string) error {
			dash := cmd.ArgsLenAtDash()
			if dash < 0 || dash > 1 || dash == len(args) || args[dash] == "" {
				return errors.New("expected [SERVICE] -- COMMAND [ARG ...]")
			}
			return o.validate(cmd, args[:dash])
		},
		RunE: func(cmd *cobra.Command, args []string) error {
			dash := cmd.ArgsLenAtDash()
			return o.runApp(cmd.Context(), strings.Join(args[:dash], ""), args[dash:])
		},
	}
	app.Flags().Var(tcp.Flag{Port: &o.port}, "port", "Select one TCP listener of the command or its children")
	host := &cobra.Command{
		Use:   "new [SERVICE] [PORT]",
		Short: "Register a running host app (pick from my port list when PORT is omitted)",
		Args:  o.validateNew,
		RunE: controlled(func(ctx context.Context, t controller, args []string) error {
			if o.port != 0 {
				args = args[:len(args)-1]
			}
			return o.newHostApp(ctx, t, strings.Join(args, ""))
		}),
	}
	container := &cobra.Command{
		Use:   "docker [SERVICE]",
		Short: "Pick a running container and route its internal TCP port via the traefik network",
		Long: `Use the selected container's Compose worktree, or the current directory
for standalone containers. Attach the container to the shared traefik network
if needed. Removing its last route undoes only connections made by my.
No published port or routing label is needed.`,
		Example: `  my traefik docker --here
  my traefik docker api --container shop-api --port 8080`,
		Args: cobra.MatchAll(cobra.MaximumNArgs(1), o.validate),
		RunE: controlled(func(ctx context.Context, t controller, args []string) error {
			return o.addContainer(ctx, t, strings.Join(args, ""))
		}),
	}
	container.Flags().Var(tcp.Flag{Port: &o.port}, "port", "Container TCP port, including undeclared ports")
	container.Flags().StringVar(&o.container, "container", "", "Select by container, project or service name")
	o.addHere(container)
	commands := []*cobra.Command{app, host, container}
	for _, cmd := range commands {
		cmd.Flags().StringVar(&o.host, "host", "", "Override the full name before .localhost")
	}
	return commands
}

const serviceAndPort = 2

func (o *options) validate(cmd *cobra.Command, args []string) error {
	if err := cobra.MaximumNArgs(serviceAndPort)(cmd, args); err != nil {
		return err
	}
	if cmd.Flags().Changed("host") && o.host == "" || slices.Contains(args, "") {
		return errors.New("empty route name or port")
	}
	return nil
}

func (o *options) validateNew(cmd *cobra.Command, args []string) error {
	if err := o.validate(cmd, args); err != nil {
		return err
	}
	if len(args) > 0 && (len(args) == serviceAndPort || tcp.PortQuery(args[0])) {
		number, err := tcp.ParsePort(args[len(args)-1])
		o.port = number
		return err
	}
	return nil
}

func (t controller) start(ctx context.Context, number tcp.Port) error {
	return t.withState(ctx, func(state *registry) error {
		instance, err := state.start(ctx, number)
		if err != nil {
			return err
		}
		return status(instance, len(state.Routes))
	})
}

func (t controller) stop(ctx context.Context) error {
	return t.withState(ctx, func(state *registry) error {
		instance, err := traefik.Inspect(ctx, configDir())
		if err != nil {
			return err
		}
		if err := traefik.Stop(ctx, instance); err != nil {
			return err
		}
		if err := state.remove(ctx, slices.Clone(state.Routes)); err != nil {
			return err
		}
		return traefik.RemoveNetwork(ctx)
	})
}

func (t controller) status(ctx context.Context) error {
	return t.withState(ctx, func(state *registry) error {
		instance, err := traefik.Inspect(ctx, configDir())
		if err != nil {
			return err
		}
		return status(instance, len(state.Routes))
	})
}

func status(i traefik.Instance, count int) error {
	address := "stopped"
	if i.ID != "" {
		address = "127.0.0.1:" + i.Port.String()
	}
	_, err := fmt.Printf("Traefik: %s (%d routes)\n", address, count)
	return err
}

func (o *options) runApp(ctx context.Context, service string, child []string) error {
	t, err := localController(ctx)
	if err != nil {
		return err
	}
	var r route
	r.Owner = os.Getpid()
	if err := o.nameRoute(ctx, &r, ".", service); err != nil {
		return err
	}
	return t.runRoute(ctx, &r, child, o.port)
}

func (o *options) newHostApp(ctx context.Context, t controller, service string) error {
	number, err := hostPort(ctx, o.screen, o.port)
	if err != nil {
		return err
	}
	var r route
	r.Port = number
	if err := o.nameRoute(ctx, &r, ".", service); err != nil {
		return err
	}
	return t.installRoute(ctx, &r, "")
}

func (o *options) addContainer(ctx context.Context, t controller, service string) error {
	c, number, err := chooseContainer(ctx, o.screen.Pick, o.container, o.port, o.here)
	if err != nil || c.ID == "" {
		return err
	}
	dir := "."
	if fsutil.Directory(c.Directory) {
		dir = c.Directory
	}
	var r route
	r.Container, r.ID, r.Port = c.Name, c.ID, number
	if err := o.nameRoute(ctx, &r, dir, service); err != nil {
		return err
	}
	return t.installRoute(ctx, &r, "")
}

func (o *options) nameRoute(ctx context.Context, r *route, dir, service string) error {
	root, repo, branch, err := projectAt(ctx, dir)
	if err != nil {
		return err
	}
	r.Root = root
	r.Host, err = hostname(service, branch, repo, o.host)
	return err
}

func (t controller) runRoute(ctx context.Context, r *route, args []string, number tcp.Port) error {
	var instance traefik.Instance
	err := t.withState(ctx, func(state *registry) error {
		if err := state.checkRoute(r); err != nil {
			return err
		}
		var startErr error
		instance, startErr = state.start(ctx, 0)
		return startErr
	})
	if err != nil {
		return err
	}
	return runApp(ctx, args, number, func(actual tcp.Port) (func() error, error) {
		r.Port = actual
		if err := t.installRoute(ctx, r, instance.ID); err != nil {
			return nil, err
		}
		return func() error {
			cleanup := context.WithoutCancel(ctx)
			return t.withState(cleanup, func(s *registry) error {
				return s.remove(cleanup, []route{*r})
			})
		}, nil
	})
}

func (t controller) installRoute(ctx context.Context, r *route, running string) error {
	return t.withState(ctx, func(state *registry) error {
		var instance traefik.Instance
		var err error
		if running == "" {
			instance, err = state.start(ctx, 0)
		} else {
			instance, err = traefik.Inspect(ctx, configDir())
			if err == nil && instance.ID != running {
				return errors.New("my traefik: proxy changed while starting the app")
			}
		}
		if err != nil {
			return err
		}
		if r.ID == "" && r.Port == instance.Port {
			return errors.New("my traefik: cannot route the proxy to its own port")
		}
		if addErr := state.add(ctx, r); addErr != nil {
			return addErr
		}
		_, err = fmt.Fprintln(os.Stderr, r.url(instance.Port), "->", r.address())
		return err
	})
}

func localController(ctx context.Context) (controller, error) {
	target, err := docker.InspectTarget(ctx)
	if err != nil {
		return controller{}, err
	}
	if !target.Local() {
		return controller{}, errors.New("my traefik: a local Docker connection is required")
	}
	return controller{target}, nil
}
