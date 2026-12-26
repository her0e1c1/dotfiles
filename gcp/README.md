# Google Cloud

`mise run sync` links `gcloud`, `bq`, `kubectl` and `k9s` into `~/.local/bin`.
Each one passes its name and arguments to the launcher, [run.sh](run.sh), which
runs the command in Docker. With Docker and Compose running, use them from any
directory that Docker can mount.
The first command pulls the pinned Google Cloud CLI, k9s and Helm images.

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
Tab completes the commands and flags of `gcloud` and the commands of `bq`, but not resource names.

The commands use the [target](#operations) that you choose with the shell function
`gcp_use`, so a project or cluster from an earlier session is never used:

| Command           | With a target                          | Without a target                     |
| ----------------- | -------------------------------------- | ------------------------------------ |
| `gcloud`, `bq`    | Use its project                        | Have no project. Pass `--project`    |
| `kubectl`, `k9s`  | Use its kubeconfig and current context | Have no cluster. Pass `--kubeconfig` |
| `gcloud auth ...` | Ignores it. All targets share sign-in  | Works                                |

`--project`, or `CLOUDSDK_CORE_PROJECT` from the shell, wins over the target.
Without a target, `CLOUDSDK_ACTIVE_CONFIG_NAME` selects a saved gcloud configuration
and its project. `gcloud config set project` has no other effect.

Sign in from any directory with `gcp login`, and with `gcp login_adc` for application
default credentials, which the Cloud SQL proxy uses. `gcp login --adc` does both, one after
the other. If Docker needs to pull an image, it shows its progress before the sign-in URL
appears. For each sign-in, open the printed URL and paste the code back. Both save to a
Docker volume that all targets share, so Terraform and SDKs on the host do not see them.

To run several commands in one container, open Bash in it with `gcp dev`. It uses
the launcher in the current directory, so Bash has the same sign-in, kubeconfig and limits.
It also has `helm`, which forgets added repositories when you exit.

`kubectl` and `k9s` use one kubeconfig for each target in a Docker volume. They do not use
`~/.kube` on the host. When `KUBECONFIG` is set, every command stops instead
of using the kubeconfig of the target. Fetch the credentials of a cluster once for each target:

```bash
gcp_use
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
- It reads all of standard input, even when the command does not use it. Inside a
  `while read` loop, add `</dev/null` so that the loop keeps its remaining lines:

```bash
while read -r project; do
  gcloud services list --project "$project" </dev/null
done <projects.txt
```

## Operations

A target is a name for one Google Cloud project and its settings. Several targets can use
the same project with different settings.

Run a task from any directory with `gcp <task>`, which `mise run sync` links into
`~/.local/bin` too. It runs the tasks of `~/dotfiles/gcp`, and `gcp` alone lists them. Tab completes the task names and the
options of a task. To run the tasks of another checkout, use
`mise run <task>` in its `gcp/` directory. On a new machine, first sign in yourself with
`gcp login`, or `gcp login --adc` if you use Cloud SQL. The sign-in creates the
shared Docker volumes. `gcp status` shows which of these steps is missing and how to fix it.

### Add a target

Do this once for each target:

```bash
gcp add-target dev --project my-project-id --env dev
gcp add-target dev-batch --project my-project-id --env dev
```

A name has lowercase letters, digits, hyphens and underscores, and starts with a
letter or digit. `--env` sets the [color of the prompt](#select-a-target). You can omit it
unless you need to [delete Cloud Storage objects or buckets](#delete-cloud-storage-objects-or-buckets).
The task does not accept a domain-scoped project ID such as `example.com:foo`.

The task copies [.env.example](.env.example) to `~/.config/gcp/dev.env`, sets
`GOOGLE_CLOUD_PROJECT` in it, and `ENVIRONMENT` if you pass `--env`, and stops if that
file exists. All worktrees share this file, and it is outside the directories that the
containers mount. Every other key starts as a comment. To set them later, run
`gcp edit-target`, which opens the selected target's file in the host's `vi`.
`gcp edit-target dev-batch` opens another target.

The other keys are optional. A command that needs a missing one stops and names it:

| Keys                                | Needed by                                                                           |
| ----------------------------------- | ----------------------------------------------------------------------------------- |
| `CLUSTER_NAME`, `GKE_LOCATION`      | Tasks `gke`, `gke-network`                                                          |
| `DEFAULT_LOCATION`, `INSTANCE_NAME` | Tasks `sql-proxy`, `sql-mysql`, `sql-upgrade-check`, `sql-schemaspy`, `sql-adminer` |
| `MYSQL_USER`, `MYSQL_PWD`           | The same tasks except `sql-proxy`                                                   |
| `MYSQL_DATABASE`                    | Task `sql-schemaspy`. `sql-mysql` opens it if it is set                             |
| `DEFAULT_LOCATION`                  | Task `build-trigger`                                                                |
| `INSTANCE_NAME`                     | Task `sql-backup`                                                                   |

### Select a target

Choose the target for this shell with the shell function `gcp_use`:

```bash
gcp_use             # choose from a list, such as dev-batch
gcp_use dev         # select dev without the list
gcp sql-mysql       # dev
k9s                 # dev
gcp_use -           # select no target
```

It sets `GCP_TARGET`, which selects the target that the tasks and the host commands use. A new
shell starts without the choice. The prompt shows the target and its project, such as
`[gcp:dev my-project-id]`, in the color of its `ENVIRONMENT`:

| `ENVIRONMENT`                      | Color  |
| ---------------------------------- | ------ |
| `dev`                              | Green  |
| `stg`, `staging`                   | Cyan   |
| `pro`, `prd`, `prod`, `production` | Red    |
| Not set, or another value          | Yellow |

`add-target` ignores `GCP_TARGET`. For one command, set it yourself:

```bash
GCP_TARGET=dev gcp sql-mysql
```

To set the default of a worktree, add one line to the local, Git-ignored `.envrc`
in its `gcp/` directory and approve it with direnv:

```bash
cd ~/worktrees/my-feature/gcp
echo 'export GCP_TARGET=dev' >> .envrc
direnv allow .
```

Entering the directory applies this default again, so run `gcp_use` after you enter it.

Tasks stop if the target or its file is missing. Sign-in and tests need no target.
The launcher and [sql.sh](sql.sh) ignore the values that the shell exports for the
keys of the file.

### Scripts

The tasks run the scripts of `scripts/` in the launcher with the project,
`DEFAULT_LOCATION`, `CLUSTER_NAME`, `GKE_LOCATION` and `INSTANCE_NAME` of the target:

```bash
gcp sql-backup --description before-release
gcp build-trigger my-trigger
gcp pubsub-listen my-topic
```

In `gcp/`, `./run.sh bash <file>` runs any other script with the same settings.

### Shared and separate parts

Each worktree runs its own scripts and Compose files. The host commands run those
of `~/dotfiles`. All checkouts using the same target share its SQL services.
Different targets have separate networks, Cloud SQL proxies and Adminer instances. Upgrade checks and SchemaSpy reports include the
target name in their paths. Run `gcp sql-down` for each target you want to stop.

All targets share the CLI sign-in and application default credentials. Each target has
its own kubeconfig, which all shells and checkouts using that target share. If a target has
several clusters, use `--context CONTEXT` with `kubectl` or `k9s` to pin one.

### Tasks

| Command                        | Purpose                                                                |
| ------------------------------ | ---------------------------------------------------------------------- |
| `gcp add-target NAME`          | Create the target file                                                 |
| `gcp edit-target`              | Open the selected target's file in `vi`                                |
| `gcp login`                    | Sign in to the `gcloud` CLI that all targets share                     |
| `gcp login_adc`                | Set the application default credentials that all targets share         |
| `gcp login --adc`              | Do both, one after the other                                           |
| `gcp status`                   | Show what the commands act on and fix each missing setup step          |
| `gcp dev`                      | Open Bash in the `gcloud` container, in the current directory          |
| `gcp gke`                      | Fetch credentials for the configured cluster                           |
| `gcp gke-network --dry-run`    | Preview the change to the GKE authorized networks                      |
| `gcp gke-network`              | Apply the change for the current public IP                             |
| `gcp sql-mysql`                | Start the Cloud SQL proxy and open the MySQL client                    |
| `gcp sql-upgrade-check`        | Check the server for a MySQL upgrade                                   |
| `gcp sql-schemaspy`            | Generate the SchemaSpy report                                          |
| `gcp sql-adminer`              | Start Adminer and print its URL                                        |
| `gcp sql-down`                 | Stop the selected target's SQL services and keep credentials           |
| `gcp sql-backup`               | Back up the Cloud SQL instance and wait for it to finish               |
| `gcp build-trigger my-trigger` | Run a Cloud Build trigger and stream its build log                     |
| `gcp pubsub-listen my-topic`   | Print the messages published to a Pub/Sub topic until stopped          |
| `gcp reset-credentials`        | Delete the shared CLI, application and Kubernetes credentials globally |

Run `gcp` to see the remaining tasks.

## Delete Cloud Storage objects or buckets

`mise run sync` installs `google_cloud_platform_delete` alongside `gcp`. It has its own
[deletion tasks](delete/mise.toml). These commands **preview** the selected objects,
their generation numbers and the total count.

```bash
google_cloud_platform_delete gcs-object --target dev gs://example-bucket/tmp/report.csv
google_cloud_platform_delete gcs-prefix --target dev gs://example-bucket/tmp/
google_cloud_platform_delete gcs-bucket --target dev gs://example-bucket
```

- `gcs-object` selects one exact name. It cannot end in `/`.
- `gcs-prefix` selects every live object whose name starts with a nonempty prefix
  ending in `/`. For example, `tmp/` includes `tmp/a/b` and the marker object `tmp/`
  if present. It excludes `tmp-old/b`.
- `gcs-bucket` selects **all live and older versions, then the bucket itself**.
  Use `gs://bucket` or `gs://bucket/` without a path. An empty bucket still requires
  confirmation. [Soft delete](https://docs.cloud.google.com/storage/docs/soft-delete)
  retention still applies.

Use literal names. Omit wildcards, `#` and empty, `.` or `..` path segments.

Pass `--target` every time. The command ignores `GCP_TARGET` and requires `ENVIRONMENT`
to be `dev`, `stg` or `staging` in the target file. Unset `CLOUDSDK_CORE_PROJECT`
and `CLOUDSDK_ACTIVE_CONFIG_NAME` first. The command uses the current gcloud account
without authentication overrides and checks that the bucket belongs to the target project.
Check the project ID carefully. The environment is a label in your local target file.

To delete, add `--execute` in a terminal. Review the fresh list, then type the project ID
and the full `gs://` URI exactly as supplied. Only the listed generations are eligible.

- `gcs-object` and `gcs-prefix` leave the bucket and older versions alone. If the
  live generation changes after the preview, deletion of that object fails.
- `gcs-bucket` deletes each listed generation by number. New versions stay untouched
  and prevent bucket deletion. The command rechecks the bucket's project, creation
  time and metadata version before deleting objects and again before deleting the bucket.

**The command stops at the first failure and leaves earlier deletions in effect.**

Preview requires access to `gcloud projects describe`, `storage.buckets.get` and
either `storage.objects.get` for one object or `storage.objects.list` for a prefix or bucket.
Deleting objects requires `storage.objects.delete`. Deleting the bucket also requires
`storage.buckets.delete`.
