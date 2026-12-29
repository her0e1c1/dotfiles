package main

import (
	"context"
	"errors"
	"fmt"
	"strings"

	"github.com/spf13/cobra"
)

const dockerForce = "--force"

func dockerMaintenanceCommands() []*cobra.Command {
	return []*cobra.Command{
		{
			Use:   "usage",
			Short: "Show Docker disk usage and reclaimable space",
			Args:  cobra.NoArgs,
			RunE: func(cmd *cobra.Command, _ []string) error {
				return run(cmd.Context(), "docker", "system", "df")
			},
		},
		{
			Use:   "clean",
			Short: "Prune unused build cache, dangling images and unused custom networks after confirmation",
			Long: `Prune unused build cache, dangling images and unused custom networks
after confirmation. Keep all containers, including stopped ones, and all volumes.`,
			Args: cobra.NoArgs,
			RunE: func(cmd *cobra.Command, _ []string) error { return cleanDocker(cmd.Context()) },
		},
		{
			Use:   purgeAction,
			Short: "Remove all containers, custom networks and volumes after confirmation",
			Long: `Preview every container, custom network and volume on the Docker host.
After one confirmation, force-remove even running containers and delete all listed
networks and volumes, including named volumes and their data. Keep images and build cache.`,
			Args: cobra.NoArgs,
			RunE: func(cmd *cobra.Command, _ []string) error { return purgeDocker(cmd.Context()) },
		},
	}
}

func dockerTarget(ctx context.Context) (string, error) {
	const format = `{{.Name}} {{ (index .Endpoints "docker").Host }}`
	target, err := quietOutput(ctx, "docker", "context", "inspect", dockerFormat, format)
	if err != nil {
		return "", fmt.Errorf("my docker: cannot determine the Docker context and endpoint: %w", err)
	}
	name, endpoint, _ := strings.Cut(target, " ")
	if name == "" || !strings.Contains(endpoint, "://") || strings.ContainsAny(target, "\r\n\t") {
		return "", errors.New("my docker: invalid Docker context or endpoint")
	}
	return target, nil
}

func checkDockerTarget(ctx context.Context, expected string) error {
	target, err := dockerTarget(ctx)
	if err != nil {
		return err
	}
	if target != expected {
		return fmt.Errorf("my docker: Docker target changed from %q to %q", expected, target)
	}
	return nil
}

func cleanDocker(ctx context.Context) error {
	target, err := dockerTarget(ctx)
	if err != nil {
		return err
	}
	builder, _, _ := strings.Cut(target, " ")
	return runDockerMaintenance(ctx, target,
		"Prune unused build cache, dangling images and unused custom networks? [y/N] ",
		[][]string{
			{"builder", "prune", "--builder", builder, "--all", dockerForce},
			{"image", "prune", dockerForce},
			{"network", "prune", dockerForce},
		})
}

func purgeDocker(ctx context.Context) error {
	target, err := dockerTarget(ctx)
	if err != nil {
		return err
	}
	var preview strings.Builder
	var commands [][]string
	for _, list := range [][]string{
		{"container", "ls", "--all", "--no-trunc", dockerFormat, "{{.ID}} {{.Names}} ({{.State}})"},
		{"network", "ls", "--filter", "type=custom", "--no-trunc", dockerFormat, "{{.ID}} {{json .Name}}"},
		{"volume", "ls", dockerFormat, "{{.Name}} ({{.Driver}})"},
	} {
		rows, err := output(ctx, "docker", list...)
		if err != nil {
			return err
		}
		if rows == "" {
			continue
		}
		remove, err := dockerPurgeCommand(list[0], rows, &preview)
		if err != nil {
			return err
		}
		commands = append(commands, remove)
	}
	if len(commands) == 0 {
		_, printErr := fmt.Println("No containers, custom networks or volumes to purge.")
		return printErr
	}
	preview.WriteString("Running containers will be killed. All volume data, including named volumes, will be lost.\n")
	preview.WriteString("Purge these resources? [y/N] ")
	return runDockerMaintenance(ctx, target, preview.String(), commands)
}

func dockerPurgeCommand(kind, rows string, preview *strings.Builder) ([]string, error) {
	args := []string{kind, dockerRemove, dockerForce, "--"}
	for row := range strings.SplitSeq(rows, "\n") {
		id, details, _ := strings.Cut(row, " ")
		if id == "" || details == "" || strings.ContainsAny(row, "\r\t") {
			return nil, fmt.Errorf("my docker purge: invalid %s record %q", kind, row)
		}
		args = append(args, id)
		preview.WriteString(kind + "  " + row + "\n")
	}
	return args, nil
}

func runDockerMaintenance(ctx context.Context, target, prompt string, commands [][]string) error {
	ok, err := confirm("Docker target: " + target + "\n" + prompt)
	if err != nil || !ok {
		return err
	}
	for _, args := range commands {
		if err := checkDockerTarget(ctx, target); err != nil {
			return err
		}
		if err := run(ctx, "docker", args...); err != nil {
			return err
		}
	}
	return nil
}
