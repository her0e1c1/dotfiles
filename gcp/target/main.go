package main

import (
	"errors"
	"fmt"
	"log"
	"maps"
	"os"
	"os/exec"
	"slices"
	"strings"

	"golang.org/x/sys/unix"
)

func main() {
	if err := run(os.Args[1:]); err != nil {
		if exit, ok := errors.AsType[*exec.ExitError](err); ok {
			os.Exit(exit.ExitCode())
		}
		log.New(os.Stderr, "", 0).Fatal(err)
	}
}

func (t *gcpTarget) compose(sql bool, args []string) error {
	docker, err := exec.LookPath("docker")
	if err != nil {
		return err
	}
	return unix.Exec(docker, append([]string{"docker", "compose"}, args...), t.environment(os.Environ(), sql))
}

func run(args []string) error {
	if len(args) < 2 {
		return errors.New("specify a GCP operation and a target file")
	}
	target, err := loadTarget(args[1])
	if err != nil {
		return err
	}
	return target.command(args[0], args[2:])
}

func (t *gcpTarget) command(op string, args []string) error {
	var err error
	switch op {
	case "project":
		_, err = fmt.Println(t.Project)
	case "status":
		_, err = fmt.Println(t.status())
	case "gcloud", "sql":
		return t.compose(op == "sql", args)
	case "presets":
		_, err = fmt.Println(strings.Join(slices.Sorted(maps.Keys(t.CB)), "\n"))
	case "cb":
		return t.runCloudBuild(args)
	default:
		return errors.New("unknown GCP operation")
	}
	return err
}
