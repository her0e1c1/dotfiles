package traefik

import (
	"context"
	"errors"
	"fmt"
	"os"
	"slices"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/docker"
	"github.com/her0e1c1/dotfiles/my/internal/fsutil"
	"github.com/her0e1c1/dotfiles/my/internal/picker"
	"github.com/her0e1c1/dotfiles/my/internal/tcp"
	"github.com/spf13/cobra"
)

const (
	removeAction = "rm"
	copyAction   = "copy"
	runAction    = "run"
	addAction    = "add"
	dockerAction = "docker"
	startAction  = "start"
	stopAction   = "stop"
	statusAction = "status"
	doctorAction = "doctor"
)

type controller struct {
	docker.Target
}

type options struct {
	pick                  picker.Picker
	here                  bool
	host, port, container string
}

func Command(pick picker.Picker) *cobra.Command {
	var opts options
	opts.pick = pick
	cmd := &cobra.Command{
		Use:   "traefik [QUERY]",
		Short: "Route local HTTP apps and Docker containers to worktree URLs",
		Long: `Pick a registered URL in fzf. Enter opens it, Ctrl-Y copies it.
Search by host, port or container name. Use --here for this worktree.

Run, add and docker start Traefik in local Docker on 127.0.0.1:8888 if needed.
URLs use [service.][branch.]repo.localhost with the shared Traefik port.
Omit the default branch. Detached worktrees use their directory (e.g. pr-123).
Outside Git use the directory name. Use --host demo to choose demo.localhost.

Docker connects selected containers to the shared traefik network. Existing
connections stay in place. Traefik ignores routing labels. Host apps must
be reachable from Docker via host.docker.internal. Use doctor to check.
Run removes its route when the command finishes. Add and docker keep
routes in ~/.config/my/traefik until rm or stop, even if the app exits.`,
		Example: `  my traefik run -- npm run dev
  my traefik run -- npm run dev -- --host 127.0.0.1
  my traefik run api -- go run ./cmd/api
  my traefik add storybook 6006
  my traefik docker api --container shop-api --port 8080
  my traefik --here`,
		Args: cobra.MaximumNArgs(1),
		RunE: opts.execute,
	}
	opts.addHere(cmd)
	for _, action := range []struct{ use, short string }{
		{"start [PORT]", "Start Traefik or show its existing port (default 8888)"},
		{"stop", "Stop Traefik, remove routes and undo network connections made by my"},
		{"status", "Show the actual HTTP port and route count"},
		{"logs", "Follow the Traefik container logs"},
		{"doctor", "Check Docker and send an HTTP HEAD request through each route"},
		{"list [QUERY]", "Print registered URLs and their targets"},
		{"open [QUERY]", "Open a registered URL in the browser"},
		{"copy [QUERY]", "Copy a registered URL"},
		{"rm [QUERY]", "Remove routes without stopping their apps" + picker.MultiSelectHelp},
	} {
		sub := &cobra.Command{Use: action.use, Short: action.short, Args: cobra.NoArgs, RunE: opts.execute}
		switch sub.Name() {
		case startAction:
			sub.Args = cobra.MatchAll(cobra.MaximumNArgs(1), tcp.ValidPorts)
		case "open", copyAction, cli.ListAction, removeAction:
			sub.Args = cobra.MaximumNArgs(1)
			opts.addHere(sub)
		case doctorAction:
			opts.addHere(sub)
		}
		cmd.AddCommand(sub)
	}
	cmd.AddCommand(opts.registrationCommands()...)
	return cmd
}

func (o *options) addHere(cmd *cobra.Command) {
	cmd.Flags().BoolVar(&o.here, "here", false, "Limit results to the current worktree or project")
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
	}
	app.Flags().StringVar(&o.port, "port", "", "Select one TCP listener of the command or its children")
	add := &cobra.Command{
		Use:   "add [SERVICE] [PORT]",
		Short: "Register a running host app (pick a port when omitted)",
		Args:  o.validate,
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
	}
	container.Flags().StringVar(&o.port, "port", "", "Container TCP port, including undeclared ports")
	container.Flags().StringVar(&o.container, "container", "", "Select by container, project or service name")
	o.addHere(container)
	commands := []*cobra.Command{app, add, container}
	for _, cmd := range commands {
		cmd.Flags().StringVar(&o.host, "host", "", "Override the full name before .localhost")
		cmd.RunE = o.execute
	}
	return commands
}

func (o *options) validate(cmd *cobra.Command, args []string) error {
	const serviceAndPort = 2
	if err := cobra.MaximumNArgs(serviceAndPort)(cmd, args); err != nil {
		return err
	}
	if cmd.Flags().Changed("host") && o.host == "" || slices.Contains(args, "") {
		return errors.New("empty route name or port")
	}
	if cmd.Flags().Changed("port") {
		return tcp.ValidPorts(cmd, []string{o.port})
	}
	if cmd.Name() == addAction && len(args) > 0 && (len(args) == serviceAndPort || tcp.PortQuery(args[0])) {
		o.port = args[len(args)-1]
		return tcp.ValidPorts(cmd, []string{o.port})
	}
	return nil
}

func (o *options) execute(cmd *cobra.Command, args []string) error {
	ctx, action := cmd.Context(), cmd.Name()
	t, err := localController(ctx)
	if err != nil {
		return err
	}
	switch action {
	case runAction, addAction, dockerAction:
		return o.register(cmd, args, t)
	case startAction, stopAction, statusAction:
		return t.manage(ctx, action, strings.Join(args, ""))
	default:
		return t.browse(ctx, o.pick, action, strings.Join(args, ""), o.here)
	}
}

func (t controller) manage(ctx context.Context, action, port string) error {
	return t.withState(ctx, func(state *registry) error {
		var instance proxyInstance
		var err error
		if action == startAction {
			instance, err = state.start(ctx, port)
		} else {
			instance, err = inspectProxy(ctx, configDir())
		}
		if err != nil {
			return err
		}
		if action == stopAction {
			if err := stopProxy(ctx, instance); err != nil {
				return err
			}
			if err := state.remove(ctx, slices.Clone(state.Routes)); err != nil {
				return err
			}
			return removeNetwork(ctx)
		}
		return instance.status(len(state.Routes))
	})
}

func (i proxyInstance) status(count int) error {
	address := "stopped"
	if i.id != "" {
		address = "127.0.0.1:" + i.port
	}
	_, err := fmt.Printf("Traefik: %s (%d routes)\n", address, count)
	return err
}

func (o *options) register(cmd *cobra.Command, args []string, t controller) error {
	ctx, action := cmd.Context(), cmd.Name()
	var child []string
	if action == runAction {
		dash := cmd.ArgsLenAtDash()
		args, child = args[:dash], args[dash:]
	} else if action == addAction && o.port != "" {
		args = args[:len(args)-1]
	}
	r, err := o.route(ctx, action, strings.Join(args, ""))
	if err != nil || r.Host == "" {
		return err
	}
	if action != runAction {
		return t.installRoute(ctx, &r, "")
	}
	return t.runRoute(ctx, &r, child, o.port)
}

func (o *options) route(ctx context.Context, action, service string) (route, error) {
	var r route
	dir := "."
	switch action {
	case dockerAction:
		c, port, err := chooseContainer(ctx, o.pick, o.container, o.port, o.here)
		if err != nil || c.ID == "" {
			return route{}, err
		}
		r.Container, r.ID, r.Port = c.Name, c.ID, port
		if fsutil.Directory(c.Directory) {
			dir = c.Directory
		}
	case addAction:
		port, err := hostPort(ctx, o.pick, o.port)
		if err != nil {
			return route{}, err
		}
		r.Port = port
	case runAction:
		r.Owner = os.Getpid()
	}
	root, repo, branch, err := projectAt(ctx, dir)
	if err != nil {
		return route{}, err
	}
	r.Root = root
	r.Host, err = hostname(service, branch, repo, o.host)
	return r, err
}

func (t controller) runRoute(ctx context.Context, r *route, args []string, port string) error {
	var instance proxyInstance
	err := t.withState(ctx, func(state *registry) error {
		if err := state.checkRoute(r); err != nil {
			return err
		}
		var startErr error
		instance, startErr = state.start(ctx, "")
		return startErr
	})
	if err != nil {
		return err
	}
	return runApp(ctx, args, port, func(actual string) (func() error, error) {
		r.Port = actual
		if err := t.installRoute(ctx, r, instance.id); err != nil {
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
		var instance proxyInstance
		var err error
		if running == "" {
			instance, err = state.start(ctx, "")
		} else {
			instance, err = inspectProxy(ctx, configDir())
			if err == nil && instance.id != running {
				return errors.New("my traefik: proxy changed while starting the app")
			}
		}
		if err != nil {
			return err
		}
		if r.ID == "" && r.Port == instance.port {
			return errors.New("my traefik: cannot route the proxy to its own port")
		}
		if addErr := state.add(ctx, r); addErr != nil {
			return addErr
		}
		_, err = fmt.Fprintln(os.Stderr, r.url(instance.port), "->", r.address())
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
