package docker

import (
	"context"
	"fmt"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

const forceFlag = "--force"

type Change struct{ args []string }

func DiskUsage(ctx context.Context) error { return process.Run(ctx, "docker", "system", "df") }

func (t Target) Run(ctx context.Context, change Change) error {
	if err := t.Check(ctx); err != nil {
		return err
	}
	return process.Run(ctx, "docker", change.args...)
}

func PlanPurge(ctx context.Context, volumes, compose bool, preview *strings.Builder) ([]Change, error) {
	var commands []Change
	for _, list := range resourceLists(volumes, compose) {
		rows, err := Output(ctx, list...)
		if err != nil {
			return nil, err
		}
		if rows == "" {
			continue
		}
		remove, err := removeResources(list[0], rows, preview)
		if err != nil {
			return nil, err
		}
		commands = append(commands, remove)
	}
	return commands, nil
}

func resourceLists(volumes, compose bool) [][]string {
	volumeList := []string{"volume", "ls", formatFlag, "{{.Name}} ({{.Driver}})"}
	lists := [][]string{
		{"container", "ls", "--all", noTruncFlag, formatFlag, "{{.ID}} {{.Names}} ({{.State}})"},
		{"network", "ls", "--filter", "type=custom", noTruncFlag, formatFlag, "{{.ID}} {{json .Name}}"},
		volumeList,
	}
	if volumes {
		lists = [][]string{append(volumeList, "--filter", "dangling=true")}
	}
	if compose {
		for i := range lists {
			lists[i] = append(lists[i], "--filter", "label=com.docker.compose.project")
		}
	}
	return lists
}

func Output(ctx context.Context, args ...string) (string, error) {
	return process.Output(ctx, "docker", args...)
}

func (t Target) PruneCommands() []Change {
	return []Change{
		{[]string{"builder", "prune", "--builder", t.name, "--all", forceFlag}},
		{[]string{"image", "prune", forceFlag}},
		{[]string{"network", "prune", forceFlag}},
	}
}

func ChangeContainers(action string, ids []string) Change {
	args := []string{action}
	if action == "rm" {
		args = append(args, forceFlag)
	}
	return Change{append(args, ids...)}
}

func removeResources(kind, rows string, preview *strings.Builder) (Change, error) {
	args := []string{kind, "rm", forceFlag, "--"}
	for row := range strings.SplitSeq(rows, "\n") {
		id, details, _ := strings.Cut(row, " ")
		if id == "" || details == "" || strings.ContainsAny(row, "\r\t") {
			return Change{}, fmt.Errorf("my docker purge: invalid %s record %q", kind, row)
		}
		args = append(args, id)
		preview.WriteString(kind + "  " + row + "\n")
	}
	return Change{args}, nil
}
