package docker

import (
	"context"
	"fmt"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/docker"
	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/util/process"
	"github.com/spf13/cobra"
)

func maintenanceCommands() []*cobra.Command {
	return []*cobra.Command{
		{
			Use:   "usage",
			Short: "Show Docker disk usage and reclaimable space",
			Args:  cobra.NoArgs,
			RunE: func(cmd *cobra.Command, _ []string) error {
				return docker.DiskUsage(cmd.Context())
			},
		},
		{
			Use:   "clean",
			Short: "Prune unused build cache, dangling images and unused custom networks after confirmation",
			Long: `Prune unused build cache, dangling images and unused custom networks
after confirmation. Keep all containers, including stopped ones, and all volumes.`,
			Args: cobra.NoArgs,
			RunE: func(cmd *cobra.Command, _ []string) error { return clean(cmd.Context()) },
		},
		newPurgeCommand(),
	}
}

func newPurgeCommand() *cobra.Command {
	var compose, volumes bool
	cmd := &cobra.Command{
		Use:   cli.PurgeAction,
		Short: "Remove containers, custom networks and volumes after confirmation",
		Long: `Preview resources on the Docker host and confirm once before removal.
By default, force-remove all containers (including running ones), custom networks
and volumes. Images and build cache are kept.
--compose matches the com.docker.compose.project label across all projects.
--volumes keeps containers and networks and skips volumes attached to any container,
including stopped containers.`,
		Example: `  my docker purge --compose
  my docker purge --compose --volumes`,
		Args: cobra.NoArgs,
		RunE: func(cmd *cobra.Command, _ []string) error {
			return purge(cmd.Context(), compose, volumes)
		},
	}
	cmd.Flags().BoolVar(&compose, "compose", false, "Limit removal to resources with a Compose project label")
	cmd.Flags().BoolVarP(&volumes, "volumes", "v", false, "Remove only unused volumes")
	return cmd
}

func clean(ctx context.Context) error {
	target, err := docker.InspectTarget(ctx)
	if err != nil {
		return err
	}
	return runMaintenance(ctx, target,
		"Prune unused build cache, dangling images and unused custom networks? [y/N] ",
		target.PruneCommands())
}

func purge(ctx context.Context, compose, volumes bool) error {
	target, err := docker.InspectTarget(ctx)
	if err != nil {
		return err
	}
	var preview strings.Builder
	commands, err := docker.PlanPurge(ctx, volumes, compose, &preview)
	if err != nil {
		return err
	}
	if len(commands) == 0 {
		_, printErr := fmt.Println("No matching Docker resources to purge.")
		return printErr
	}
	if !volumes {
		preview.WriteString("Listed running containers will be killed.\n")
	}
	preview.WriteString("Data in listed volumes, including named volumes, will be lost.\n")
	preview.WriteString("Purge these resources? [y/N] ")
	return runMaintenance(ctx, target, preview.String(), commands)
}

func runMaintenance(ctx context.Context, target docker.Target, prompt string, commands []docker.Change) error {
	ok, err := process.Confirm("Docker target: " + target.String() + "\n" + prompt)
	if err != nil || !ok {
		return err
	}
	for _, change := range commands {
		if err := target.Run(ctx, change); err != nil {
			return err
		}
	}
	return nil
}
