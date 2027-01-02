package docker

import (
	"context"
	"encoding/json"
	"fmt"
	"os"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"golang.org/x/term"
)

const (
	formatFlag  = "--format"
	noTruncFlag = "--no-trunc"
)

type Mount struct {
	Type        string `json:"type"`
	Name        string `json:"name"`
	Source      string `json:"source"`
	Destination string `json:"destination"`
	RW          bool   `json:"rw"`
}

type Binding struct {
	HostIP   string `json:"hostIp"`
	HostPort string `json:"hostPort"`
}

type State string

const (
	Running    State = "running"
	Exited     State = "exited"
	Restarting State = "restarting"
)

type Container struct {
	ID        string               `json:"id"`
	Name      string               `json:"name"`
	State     State                `json:"state"`
	Health    string               `json:"health"`
	ExitCode  int                  `json:"exitCode"`
	Started   string               `json:"started"`
	Image     string               `json:"image"`
	Mounts    []Mount              `json:"mounts"`
	Project   string               `json:"project"`
	Service   string               `json:"service"`
	Directory string               `json:"directory"`
	Workdir   string               `json:"workdir"`
	Ports     map[string][]Binding `json:"ports"`
}

type Reader func(context.Context, string, ...string) (string, error)

func InspectContainers(ctx context.Context, read Reader, all bool) ([]Container, error) {
	list := []string{"ps", "--quiet", noTruncFlag}
	if all {
		list = append(list, "--all")
	} else {
		list = append(list, "--filter", "status="+string(Running))
	}
	ids, err := read(ctx, "docker", list...)
	if err != nil || ids == "" {
		return nil, err
	}
	const format = `{"id":{{json .Id}},"name":{{json .Name}},"state":{{json .State.Status}},` +
		`"health":{{with index .State "Health"}}{{json .Status}}{{else}}""{{end}},` +
		`"exitCode":{{json .State.ExitCode}},"started":{{json .State.StartedAt}},` +
		`"image":{{json .Config.Image}},"mounts":{{json .Mounts}},"workdir":{{json .Config.WorkingDir}},` +
		`{{with index .Config "Labels"}}` +
		`"project":{{json (index . "com.docker.compose.project")}},` +
		`"service":{{json (index . "com.docker.compose.service")}},` +
		`"directory":{{json (index . "com.docker.compose.project.working_dir")}},{{end}}` +
		`"ports":{{json .NetworkSettings.Ports}}}`
	args := append([]string{"container", "inspect", formatFlag, format}, strings.Fields(ids)...)
	data, err := read(ctx, "docker", args...)
	if err != nil {
		return nil, err
	}
	var containers []Container
	for line := range strings.SplitSeq(data, "\n") {
		var info Container
		if err := json.Unmarshal([]byte(line), &info); err != nil {
			return nil, fmt.Errorf("my docker: reading container details: %w", err)
		}
		containers = append(containers, info)
	}
	return containers, nil
}

func Exec(ctx context.Context, id string, child []string) error {
	args := []string{"exec", "-i"}
	if term.IsTerminal(int(os.Stdin.Fd())) && term.IsTerminal(int(os.Stdout.Fd())) {
		args = append(args, "-t")
	}
	args = append(args, id)
	cmd := process.Command(ctx, "docker", append(args, child...)...)
	cmd.Stdin, cmd.Stdout = os.Stdin, os.Stdout
	cmd.Env = append(cmd.Environ(), "DOCKER_CLI_HINTS=false")
	return cmd.Run()
}

func Shell(ctx context.Context, id string) error {
	return process.Run(ctx, "docker", "exec", "--detach-keys", "ctrl-q,q", "-it", id, "sh")
}

func Logs(ctx context.Context, id, since string, follow bool) error {
	args := []string{"logs", "--tail", "100"}
	if since != "" {
		args = []string{"logs", "--since", since}
	}
	if follow {
		args = append(args, "--follow")
	}
	return process.Run(ctx, "docker", append(args, id)...)
}

func Stop(ctx context.Context, id string) error { return process.Run(ctx, "docker", "stop", id) }

func ExposedPorts(ctx context.Context, id string) (map[string]json.RawMessage, error) {
	const format = `{{json (index .Config "ExposedPorts")}}`
	raw, err := process.Output(ctx, "docker", "container", "inspect", formatFlag, format, id)
	if err != nil {
		return nil, err
	}
	var exposed map[string]json.RawMessage
	if err = json.Unmarshal([]byte(raw), &exposed); err != nil {
		return nil, fmt.Errorf("my traefik: reading exposed ports: %w", err)
	}
	return exposed, nil
}

func LogsPreview(id string) string { return "docker logs --tail 30 " + id + " 2>&1" }
