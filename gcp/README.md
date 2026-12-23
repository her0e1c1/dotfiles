# Google Cloud

`mise run sync` links `gcloud`, `bq`, `kubectl` and `k9s` into `~/.local/bin`.
Each one passes its name and arguments to the launcher, [run.sh](run.sh), which
runs the command in Docker. With Docker and Compose running, use them from any
directory that Docker can mount.
The first command pulls the pinned Google Cloud CLI and k9s images.

```bash
gcloud --version
gcloud config get-value project
bq version
kubectl version --client
k9s version
```

The launcher uses [compose.yaml](compose.yaml) alone. It mounts the current
directory at the same path, so run it from the directory containing your
files.

The commands use the [target](#operations) that you choose with the shell function
`gcloud_projects`, so a project or cluster from an earlier session is never used:

| Command           | With a target                          | Without a target                     |
| ----------------- | -------------------------------------- | ------------------------------------ |
| `gcloud`, `bq`    | Use its project                        | Have no project. Pass `--project`    |
| `kubectl`, `k9s`  | Use its kubeconfig and current context | Have no cluster. Pass `--kubeconfig` |
| `gcloud auth ...` | Ignores it. All targets share sign-in  | Works                                |

`--project`, or `CLOUDSDK_CORE_PROJECT` from the shell, wins over the target.
Without a target, `CLOUDSDK_ACTIVE_CONFIG_NAME` selects a saved gcloud configuration
and its project. `gcloud config set project` has no other effect.

Sign in from any of those directories with the shell functions `gcloud_login`,
and `gcloud_login_adc` for application default credentials. They use the `gcloud`
that runs there. For the launcher, they save to the same Docker volume as
`mise run login` and `mise run auth`.

To run several commands in one container, open Bash in it with the shell function
`gcloud_dev`. It uses the launcher, so it has the same sign-in, kubeconfig and limits.

`kubectl` and `k9s` use one kubeconfig for each target in a Docker volume. They do not use
`~/.kube` on the host. When `KUBECONFIG` is set, every command stops instead
of using the kubeconfig of the target. Fetch the credentials of a cluster once for each target:

```bash
gcloud_projects
gcloud container clusters get-credentials CLUSTER --location LOCATION
kubectl get pods
k9s
```

The launcher has these limits:

- It cannot run in `/` or in a directory whose path contains `:`. On macOS, the
  directory must also be in Docker Desktop's file sharing list.
- It cannot read files outside the current directory, such as the `../base` of a
  Kustomize overlay.
- It cannot save files outside the current directory, not even in `/tmp` or the
  home directory. Such a command fails, but what it created in Google Cloud, such
  as a service account key, stays there.
- `gcloud compute ssh` fails, because it keeps its SSH key in the home directory
  of the container.
- The host cannot reach the ports that `kubectl port-forward`, `kubectl proxy`
  or a k9s port forward opens.
- The image has no Helm. `kubectl kustomize --enable-helm`, which the `kk` alias
  runs, fails on a kustomization that contains Helm charts.
- It reads all of standard input, even when the command does not use it. Inside a
  `while read` loop, add `</dev/null` so that the loop keeps its remaining lines:

```bash
while read -r project; do
  gcloud services list --project "$project" </dev/null
done <projects.txt
```

## Operations

A target is a name for one Google Cloud project and its settings. Run the tasks
from `gcp/` in any checkout. On a new machine, first sign in yourself with
`mise run login` and, for Cloud SQL, `mise run auth`. These tasks create the
shared Docker volumes.

### Add a target

Do this once for each project:

```bash
cd ~/dotfiles/gcp
mise run add-target foo-dev
```

Without a name, the task lists the existing targets and asks for one. A name has
lowercase letters, digits, hyphens and underscores, and starts with a letter or digit.

The task creates `~/.config/gcp/foo-dev.env` from [.env.example](.env.example).
All worktrees share this file, and it is outside the mounted workspace. Every key
starts as a comment. Only `GOOGLE_CLOUD_PROJECT` is needed: uncomment it and set your
project. Run the task again to add missing keys. It keeps your values. Copy any values
you still need from the old `gcp/.env` and remove that file from the mounted workspace.

The other keys are optional. A command that needs a missing one stops and names it:

| Keys                                | Needed by                                                                                |
| ----------------------------------- | ---------------------------------------------------------------------------------------- |
| `CLUSTER_NAME`, `GKE_LOCATION`      | Tasks `gke`, `gke-network`, `k9s`                                                        |
| `DEFAULT_LOCATION`, `INSTANCE_NAME` | Tasks `proxy-sql`, `mysql`, `sql`, `mysql-table`, `mysqlsh`, `schemaspy`, `adminer`      |
| `MYSQL_USER`, `MYSQL_PWD`           | The same tasks except `proxy-sql`                                                        |
| `MYSQL_DATABASE`                    | Tasks `mysql-table`, `schemaspy`. `mysql` and `sql` open it if it is set                 |
| `DEFAULT_LOCATION`                  | Scripts in `scripts/cloudbuild/`                                                         |
| `INSTANCE_NAME`                     | `backup.sh`, `patch-*.sh` and `restore.sh` in `scripts/mysql/`                           |
| `BACKUP_INSTANCE`                   | None. If it is set, `restore.sh` reads backups from it and does not need `INSTANCE_NAME` |
| `MACHINE_TYPE`, `VERSION`           | `patch-machine-type.sh` and `patch-version.sh`, only when you pass no argument           |

### Select a target

Choose the target for this shell from a list with the shell function `gcloud_projects`:

```bash
gcloud_projects     # choose foo-prod
mise run k9s        # foo-prod
```

It sets `GCP_TARGET`, which selects the target that the tasks and the host commands use. A new shell
starts without the choice. `add-target` ignores `GCP_TARGET`. For one command, set it yourself:

```bash
GCP_TARGET=foo-dev mise run mysql
```

To set the default of a worktree, add one line to the local, Git-ignored `.envrc`
in its `gcp/` directory and approve it with direnv:

```bash
cd ~/worktrees/foo-dev/gcp
echo 'export GCP_TARGET=foo-dev' >> .envrc
direnv allow .
```

Entering the directory applies this default again, so run `gcloud_projects` after you enter it.

Operations stop if the target or its file is missing. Sign-in, image pulls and
tests need no target. [compose.sh](compose.sh) ignores exported connection settings.

### Shared and separate parts

Each worktree runs its own scripts. All checkouts using the same target share
its Compose services. Different targets have separate networks, Cloud SQL
proxies and Adminer instances. Schema dumps, upgrade checks and SchemaSpy
reports include the target name in their paths. Run `mise run down` for each
target you want to stop, even if its file has already been removed.

All targets share the CLI sign-in and application default credentials. Each target has
its own kubeconfig, which all shells and checkouts using that target share. If a target has
several clusters, use `kubectl --context CONTEXT` or `mise run k9s` to pin one.

### Tasks

| Command                          | Purpose                                                                |
| -------------------------------- | ---------------------------------------------------------------------- |
| `mise run login`                 | Sign in to the CLI, including the host launcher                        |
| `mise run auth`                  | Set application default credentials for Cloud SQL                      |
| `mise run add-target foo-dev`    | Create the target file or add missing keys as comments                 |
| `mise run bash`                  | Open a temporary Google Cloud CLI shell                                |
| `mise run gke`                   | Fetch credentials for the configured cluster                           |
| `mise run k9s`                   | Open k9s on that cluster, regardless of the current context            |
| `mise run gke-network --dry-run` | Preview the change to the GKE authorized networks                      |
| `mise run gke-network`           | Apply the change for the current public IP                             |
| `mise run mysql`                 | Start the Cloud SQL proxy and open the MySQL client                    |
| `mise run down`                  | Stop the selected target's services and keep credentials               |
| `mise run reset-credentials`     | Delete the shared CLI, application and Kubernetes credentials globally |

Run `mise tasks` to see the remaining commands.
