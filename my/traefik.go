package main

import (
	"context"
	"errors"
	"fmt"
	"os"
	"slices"
	"strings"

	"github.com/spf13/cobra"
)

const (
	traefikRun    = "run"
	traefikAdd    = "add"
	traefikDocker = "docker"
	traefikStart  = "start"
	traefikStop   = "stop"
	traefikStatus = "status"
	traefikDoctor = "doctor"
)

type traefikOptions struct {
	here                  bool
	host, port, container string
}

func traefikCommand() *cobra.Command {
	var opts traefikOptions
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
		{"rm [QUERY]", "Remove routes without stopping their apps" + multiSelectHelp},
	} {
		sub := &cobra.Command{Use: action.use, Short: action.short, Args: cobra.NoArgs, RunE: opts.execute}
		switch sub.Name() {
		case traefikStart:
			sub.Args = cobra.MatchAll(cobra.MaximumNArgs(1), validPorts)
		case dockerOpen, dockerCopy, dockerList, dockerRemove:
			sub.Args = cobra.MaximumNArgs(1)
			opts.addHere(sub)
		case traefikDoctor:
			opts.addHere(sub)
		}
		cmd.AddCommand(sub)
	}
	cmd.AddCommand(opts.registrationCommands()...)
	return cmd
}

func (o *traefikOptions) addHere(cmd *cobra.Command) {
	cmd.Flags().BoolVar(&o.here, "here", false, "Limit results to the current worktree or project")
}

func (o *traefikOptions) registrationCommands() []*cobra.Command {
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
	docker := &cobra.Command{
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
	docker.Flags().StringVar(&o.port, "port", "", "Container TCP port, including undeclared ports")
	docker.Flags().StringVar(&o.container, "container", "", "Select by container, project or service name")
	o.addHere(docker)
	commands := []*cobra.Command{app, add, docker}
	for _, cmd := range commands {
		cmd.Flags().StringVar(&o.host, "host", "", "Override the full name before .localhost")
		cmd.RunE = o.execute
	}
	return commands
}

func (o *traefikOptions) validate(cmd *cobra.Command, args []string) error {
	const serviceAndPort = 2
	if err := cobra.MaximumNArgs(serviceAndPort)(cmd, args); err != nil {
		return err
	}
	if cmd.Flags().Changed("host") && o.host == "" || slices.Contains(args, "") {
		return errors.New("empty route name or port")
	}
	if cmd.Flags().Changed("port") {
		return validPorts(cmd, []string{o.port})
	}
	if cmd.Name() == traefikAdd && len(args) > 0 && (len(args) == serviceAndPort || portQuery(args[0])) {
		o.port = args[len(args)-1]
		return validPorts(cmd, []string{o.port})
	}
	return nil
}

func (o *traefikOptions) execute(cmd *cobra.Command, args []string) error {
	ctx, action := cmd.Context(), cmd.Name()
	target, err := inspectDockerTarget(ctx)
	if err != nil {
		return err
	}
	if !target.local() {
		return errors.New("my traefik: a local Docker connection is required")
	}
	switch action {
	case traefikRun, traefikAdd, traefikDocker:
		return o.register(cmd, args, target)
	case traefikStart, traefikStop, traefikStatus:
		return target.manageTraefik(ctx, action, strings.Join(args, ""))
	default:
		return target.browseTraefik(ctx, action, strings.Join(args, ""), o.here)
	}
}

func (t dockerTarget) manageTraefik(ctx context.Context, action, port string) error {
	return t.withTraefik(ctx, func(state *traefikState) error {
		var instance traefikInstance
		var err error
		if action == traefikStart {
			instance, err = state.start(ctx, port)
		} else {
			instance, err = inspectTraefik(ctx, traefikDir())
		}
		if err != nil {
			return err
		}
		if action == traefikStop {
			if err := stopTraefik(ctx, instance); err != nil {
				return err
			}
			if err := state.remove(ctx, slices.Clone(state.Routes)); err != nil {
				return err
			}
			return removeTraefikNetwork(ctx)
		}
		return instance.status(len(state.Routes))
	})
}

func (i traefikInstance) status(count int) error {
	address := "stopped"
	if i.id != "" {
		address = "127.0.0.1:" + i.port
	}
	_, err := fmt.Printf("Traefik: %s (%d routes)\n", address, count)
	return err
}

func (o *traefikOptions) register(cmd *cobra.Command, args []string, t dockerTarget) error {
	ctx, action := cmd.Context(), cmd.Name()
	var child []string
	if action == traefikRun {
		dash := cmd.ArgsLenAtDash()
		args, child = args[:dash], args[dash:]
	} else if action == traefikAdd && o.port != "" {
		args = args[:len(args)-1]
	}
	route, err := o.route(ctx, action, strings.Join(args, ""))
	if err != nil || route.Host == "" {
		return err
	}
	if action != traefikRun {
		return t.installRoute(ctx, &route, "")
	}
	return t.runApp(ctx, &route, child, o.port)
}

func (o *traefikOptions) route(ctx context.Context, action, service string) (traefikRoute, error) {
	var route traefikRoute
	dir := "."
	switch action {
	case traefikDocker:
		c, port, err := chooseTraefikContainer(ctx, o.container, o.port, o.here)
		if err != nil || c.id == "" {
			return traefikRoute{}, err
		}
		route.Container, route.ID, route.Port = c.name, c.id, port
		if directory(c.directory) {
			dir = c.directory
		}
	case traefikAdd:
		port, err := traefikHostPort(ctx, o.port)
		if err != nil {
			return traefikRoute{}, err
		}
		route.Port = port
	case traefikRun:
		route.Owner = os.Getpid()
	}
	root, repo, branch, err := traefikProject(ctx, dir)
	if err != nil {
		return traefikRoute{}, err
	}
	route.Root = root
	route.Host, err = traefikHost(service, branch, repo, o.host)
	return route, err
}

func traefikHostPort(ctx context.Context, port string) (string, error) {
	if port == "" {
		selected, err := pickPort(ctx)
		if err != nil {
			return "", err
		}
		port = selected
	}
	fields, err := quietOutput(ctx, "lsof", "-nP", "-iTCP:"+port, "-sTCP:LISTEN", "-Fn")
	if err != nil || fields == "" {
		return "", fmt.Errorf("my traefik add: no visible TCP listener on port %s. Check lsof and the app", port)
	}
	return port, checkTraefikListener(fields, port)
}

func (t dockerTarget) runApp(ctx context.Context, r *traefikRoute, args []string, port string) error {
	var instance traefikInstance
	err := t.withTraefik(ctx, func(state *traefikState) error {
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
	return runTraefikApp(ctx, args, port, func(actual string) (func() error, error) {
		r.Port = actual
		if err := t.installRoute(ctx, r, instance.id); err != nil {
			return nil, err
		}
		return func() error {
			cleanup := context.WithoutCancel(ctx)
			return t.withTraefik(cleanup, func(s *traefikState) error {
				return s.remove(cleanup, []traefikRoute{*r})
			})
		}, nil
	})
}

func (t dockerTarget) installRoute(ctx context.Context, r *traefikRoute, running string) error {
	return t.withTraefik(ctx, func(state *traefikState) error {
		var instance traefikInstance
		var err error
		if running == "" {
			instance, err = state.start(ctx, "")
		} else {
			instance, err = inspectTraefik(ctx, traefikDir())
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
