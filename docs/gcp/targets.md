# Google Cloud targets and tasks

A target is a name for one Google Cloud project and its settings. Several targets can use
the same project with different settings.

Run a task from any directory with `gcp <task>`, which `mise run sync` links into
`~/.local/bin` too. It runs the tasks of `~/dotfiles/gcp`, and `gcp` alone lists them. Tab completes the task names and the
options of a task. To run the tasks of another checkout, use
`mise run <task>` in its `gcp/` directory. On a new machine, first sign in yourself with
`gcp login`, or `gcp login --adc` if you use Cloud SQL. The sign-in creates the
shared Docker volumes. `gcp status` shows which of these steps is missing and how to fix it.

## Add a target

Do this once for each target:

```bash
gcp add-target dev --project my-project-id
gcp add-target dev-batch --project my-project-id
```

A name has lowercase letters, digits, hyphens and underscores, and starts with a
letter or digit. The task does not accept a domain-scoped project ID such as `example.com:foo`.

The first command copies [.env.example](../../gcp/.env.example) to `~/.config/gcp/dev.env` and sets
`GOOGLE_CLOUD_PROJECT`. It stops if the file already exists. All worktrees share this file,
which lives outside the directories that the containers mount. Every other key starts as
a comment. To set them later, run `gcp edit-target` to open the selected target's file
in the host's `vi`.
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

## Select a target

Choose the target for this shell with the shell function `gcp_use`:

```bash
gcp_use             # choose from a list, such as dev-batch
gcp_use dev         # select dev without the list
gcp sql-mysql       # dev
k9s                 # dev
gcp_use -           # select no target
```

It sets `GCP_TARGET`, which selects the target that the tasks and the host commands use. A new
shell starts without the choice. The prompt shows the target and its project in yellow,
for example `[gcp:dev my-project-id]`.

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
The launcher and [sql.sh](../../gcp/sql.sh) ignore the values that the shell exports for the
keys of the file.

## Scripts

The tasks run the scripts of `scripts/` in the launcher with the project,
`DEFAULT_LOCATION`, `CLUSTER_NAME`, `GKE_LOCATION` and `INSTANCE_NAME` of the target:

```bash
gcp sql-backup --description before-release
gcp build-trigger my-trigger
gcp pubsub-listen my-topic
```

In `gcp/`, `./run.sh bash <file>` runs any other script with the same settings.

## Shared and separate parts

Each worktree runs its own scripts and Compose files. The host commands run those
of `~/dotfiles`. All checkouts using the same target share its SQL services.
Different targets have separate networks, Cloud SQL proxies and Adminer instances. Upgrade checks and SchemaSpy reports include the
target name in their paths. Run `gcp sql-down` for each target you want to stop.

All targets share the CLI sign-in and application default credentials. Each target has
its own kubeconfig, which all shells and checkouts using that target share. If a target has
several clusters, use `--context CONTEXT` with `kubectl` or `k9s` to pin one.

## Tasks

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
| `gcp port-forward pod/db 5432` | Reach port 5432 of `pod/db` at `127.0.0.1:5432` until Ctrl-C           |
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
