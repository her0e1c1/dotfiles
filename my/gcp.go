package main

import (
	"context"
	"errors"
	"fmt"
	"maps"
	"os"
	"os/exec"
	"regexp"
	"slices"
	"strings"

	"github.com/BurntSushi/toml"
	"golang.org/x/sys/unix"
)

type gcpTarget struct {
	Project       string `toml:"project"`
	Location      string `toml:"location"`
	DeleteEnabled bool   `toml:"delete_enabled"`
	GKE           struct {
		Cluster  string `toml:"cluster"`
		Location string `toml:"location"`
	} `toml:"gke"`
	SQL struct {
		Instance string `toml:"instance"`
		User     string `toml:"user"`
		Password string `toml:"password"`
		Database string `toml:"database"`
	} `toml:"sql"`
	Billing struct {
		Table string `toml:"table"`
	} `toml:"billing"`
	CB map[string]buildPreset `toml:"cb"`
}

var projectID = regexp.MustCompile(`^[a-z][a-z0-9-]{4,28}[a-z0-9]$`)

func loadTarget(path string) (*gcpTarget, error) {
	var target gcpTarget
	meta, err := toml.DecodeFile(path, &target)
	if err != nil {
		if parse, ok := errors.AsType[toml.ParseError](err); ok {
			return nil, fmt.Errorf("%s: invalid TOML at line %d", path, parse.Position.Line)
		}
		if errors.Is(err, os.ErrNotExist) {
			return nil, fmt.Errorf("Missing %s. Create a target with gcp add-target", path)
		}
		return nil, fmt.Errorf("cannot read %s, check the TOML field types", path)
	}
	if err := validateTargetKeys(&meta); err != nil {
		return nil, fmt.Errorf("%s: %w", path, err)
	}
	if target.Project != "" && !projectID.MatchString(target.Project) {
		return nil, fmt.Errorf("%s: invalid project ID", path)
	}
	for name := range target.CB {
		if !buildName.MatchString(name) {
			return nil, fmt.Errorf("%s: invalid Cloud Build preset name", path)
		}
	}
	return &target, nil
}

func validateTargetKeys(meta *toml.MetaData) error {
	if keys := meta.Undecoded(); len(keys) > 0 {
		return fmt.Errorf("unknown setting %s", keys[0])
	}
	for _, key := range meta.Keys() {
		for i, part := range key {
			if key[0] == "cb" && (i == 1 || i == 3) {
				continue
			}
			if part != strings.ToLower(part) {
				return fmt.Errorf("use lowercase field names in %s", key)
			}
		}
	}
	return nil
}

func (t *gcpTarget) status() string {
	lines := []string{t.Project}
	for key, value := range map[string]string{
		"location": t.Location, "sql.instance": t.SQL.Instance,
		"gke.cluster": t.GKE.Cluster, "gke.location": t.GKE.Location,
		"sql.user": t.SQL.User, "sql.password": t.SQL.Password,
	} {
		if value != "" {
			lines = append(lines, key)
		}
	}
	slices.Sort(lines[1:])
	return strings.Join(lines, "\n")
}

func (t *gcpTarget) environment(parent []string, sql bool) []string {
	values := map[string]string{
		"GOOGLE_CLOUD_PROJECT": t.Project, "DEFAULT_LOCATION": t.Location,
		"INSTANCE_NAME": t.SQL.Instance, "DELETE_ENABLED": "",
		"CLUSTER_NAME": "", "GKE_LOCATION": "", "BILLING_TABLE": "",
		"MYSQL_USER": "", "MYSQL_PWD": "", "MYSQL_DATABASE": "",
	}
	if sql {
		values["MYSQL_USER"] = t.SQL.User
		values["MYSQL_PWD"] = t.SQL.Password
		values["MYSQL_DATABASE"] = t.SQL.Database
	} else {
		values["CLUSTER_NAME"] = t.GKE.Cluster
		values["GKE_LOCATION"] = t.GKE.Location
		values["BILLING_TABLE"] = t.Billing.Table
		if t.DeleteEnabled {
			values["DELETE_ENABLED"] = "ON"
		}
	}
	env := slices.DeleteFunc(parent, func(entry string) bool {
		key, _, _ := strings.Cut(entry, "=")
		_, managed := values[key]
		return managed
	})
	for key, value := range values {
		if value != "" {
			env = append(env, key+"="+value)
		}
	}
	return env
}

func (t *gcpTarget) compose(sql bool, args []string) error {
	docker, err := exec.LookPath("docker")
	if err != nil {
		return err
	}
	return unix.Exec(docker, append([]string{"docker", "compose"}, args...), t.environment(os.Environ(), sql))
}

func selectedTarget() (string, error) {
	name := os.Getenv("GCP_TARGET")
	if !targetName.MatchString(name) {
		return "", errors.New("choose a target with gcp_use")
	}
	return targetPath(name), nil
}

func gcpCommand(ctx context.Context, args []string) error {
	if len(args) == 0 {
		return errors.New("missing GCP operation")
	}
	op := args[0]
	args = args[1:]
	if len(args) == 0 {
		path, err := selectedTarget()
		if err != nil {
			return err
		}
		args = []string{path}
	}
	target, err := loadTarget(args[0])
	if err != nil {
		return err
	}
	return target.command(ctx, op, args[1:])
}

func (t *gcpTarget) command(ctx context.Context, op string, args []string) error {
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
		return runCloudBuild(ctx, t, args)
	default:
		return errors.New("unknown GCP operation")
	}
	return err
}
