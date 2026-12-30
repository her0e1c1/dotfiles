package main

import (
	"context"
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

func cleanDocker(ctx context.Context) error {
	target, err := inspectDockerTarget(ctx)
	if err != nil {
		return err
	}
	return runDockerMaintenance(ctx, target,
		"Prune unused build cache, dangling images and unused custom networks? [y/N] ",
		[][]string{
			{"builder", "prune", "--builder", target.name, "--all", dockerForce},
			{"image", "prune", dockerForce},
			{"network", "prune", dockerForce},
		})
}

func purgeDocker(ctx context.Context) error {
	target, err := inspectDockerTarget(ctx)
	if err != nil {
		return err
	}
	var preview strings.Builder
	var commands [][]string
	for _, list := range [][]string{
		{"container", "ls", "--all", dockerNoTrunc, dockerFormat, "{{.ID}} {{.Names}} ({{.State}})"},
		{"network", "ls", "--filter", "type=custom", dockerNoTrunc, dockerFormat, "{{.ID}} {{json .Name}}"},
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

func runDockerMaintenance(ctx context.Context, target dockerTarget, prompt string, commands [][]string) error {
	ok, err := confirm("Docker target: " + target.String() + "\n" + prompt)
	if err != nil || !ok {
		return err
	}
	for _, args := range commands {
		if err := target.check(ctx); err != nil {
			return err
		}
		if err := run(ctx, "docker", args...); err != nil {
			return err
		}
	}
	return nil
}
