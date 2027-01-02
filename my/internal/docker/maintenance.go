package docker

import (
	"context"
	"fmt"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/cli"
	"github.com/her0e1c1/dotfiles/my/internal/process"
	"github.com/spf13/cobra"
)

const forceFlag = "--force"

func maintenanceCommands() []*cobra.Command {
	return []*cobra.Command{
		{
			Use:   "usage",
			Short: "Show Docker disk usage and reclaimable space",
			Args:  cobra.NoArgs,
			RunE: func(cmd *cobra.Command, _ []string) error {
				return process.Run(cmd.Context(), "docker", "system", "df")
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
	target, err := InspectTarget(ctx)
	if err != nil {
		return err
	}
	return runMaintenance(ctx, target,
		"Prune unused build cache, dangling images and unused custom networks? [y/N] ",
		[][]string{
			{"builder", "prune", "--builder", target.name, "--all", forceFlag},
			{"image", "prune", forceFlag},
			{"network", "prune", forceFlag},
		})
}

func purge(ctx context.Context, compose, volumes bool) error {
	target, err := InspectTarget(ctx)
	if err != nil {
		return err
	}
	var preview strings.Builder
	var commands [][]string
	volumeList := []string{"volume", "ls", formatFlag, "{{.Name}} ({{.Driver}})"}
	lists := [][]string{
		{"container", "ls", "--all", noTruncFlag, formatFlag, "{{.ID}} {{.Names}} ({{.State}})"},
		{"network", "ls", "--filter", "type=custom", noTruncFlag, formatFlag, "{{.ID}} {{json .Name}}"},
		volumeList,
	}
	if volumes {
		lists = [][]string{append(volumeList, "--filter", "dangling=true")}
	}
	for _, list := range lists {
		if compose {
			list = append(list, "--filter", "label=com.docker.compose.project")
		}
		rows, err := process.Output(ctx, "docker", list...)
		if err != nil {
			return err
		}
		if rows == "" {
			continue
		}
		remove, err := purgeCommand(list[0], rows, &preview)
		if err != nil {
			return err
		}
		commands = append(commands, remove)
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

func purgeCommand(kind, rows string, preview *strings.Builder) ([]string, error) {
	args := []string{kind, removeAction, forceFlag, "--"}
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

func runMaintenance(ctx context.Context, target Target, prompt string, commands [][]string) error {
	ok, err := process.Confirm("Docker target: " + target.String() + "\n" + prompt)
	if err != nil || !ok {
		return err
	}
	for _, args := range commands {
		if err := target.Check(ctx); err != nil {
			return err
		}
		if err := process.Run(ctx, "docker", args...); err != nil {
			return err
		}
	}
	return nil
}
