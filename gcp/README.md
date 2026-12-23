# Google Cloud

## Set up a project

Start Docker with Compose. Run `mise run sync` from the repository root to link
`gcloud`, `bq`, `kubectl` and `k9s` into `~/.local/bin`. The first command pulls the images.

```bash
cd ~/dotfiles/gcp
mise run login               # once per machine
mise run auth                # only for Cloud SQL
mise run add-target foo-dev  # once per project
```

A **target** names a project and its settings. In `~/.config/gcp/foo-dev.env`,
uncomment `GOOGLE_CLOUD_PROJECT` and set your project ID. That's the only required
key. See [.env.example](.env.example) for the settings each operation uses.

```bash
gcloud_projects                  # choose foo-dev for this shell
gcloud config get-value project  # check the project before making changes
```

All checkouts share the target files. Rerun `add-target` to append missing keys
as comments. Without a name it lists targets and prompts for one. It ignores
the current selection.

## Choose a target

| Scope         | How to select `foo-dev`                                                                                                |
| ------------- | ---------------------------------------------------------------------------------------------------------------------- |
| One command   | `GCP_TARGET=foo-dev mise run mysql`                                                                                    |
| Current shell | Run `gcloud_projects` or `export GCP_TARGET=foo-dev`                                                                   |
| Worktree      | Put `export GCP_TARGET=foo-dev` in `gcp/.envrc` and run `direnv allow .` there. Reentering the directory reapplies it. |

Host commands use the selected project and kubeconfig. Without a target, pass
`--project` or `--kubeconfig`. A saved project takes effect only if you explicitly
select a configuration with `CLOUDSDK_ACTIVE_CONFIG_NAME` and have no target.
`--project` and an exported `CLOUDSDK_CORE_PROJECT` override the target on the host.
The launcher stops if you set `KUBECONFIG`.

## Operations

Run `mise` from `gcp/` or below. Tasks use the target file and ignore connection
settings exported by the shell. Run `mise tasks` for the full list.

| Command                               | Purpose                                                                |
| ------------------------------------- | ---------------------------------------------------------------------- |
| `mise run bash`                       | Open the CLI shell in the current workspace directory                  |
| `mise run sh scripts/mysql/backup.sh` | Run a script from this checkout                                        |
| `mise run gke`                        | Fetch credentials for `CLUSTER_NAME` in `GKE_LOCATION`                 |
| `mise run k9s`                        | Pin that cluster even if the current context changes                   |
| `mise run gke-network --dry-run`      | Preview the authorized IP change. Omit `--dry-run` to apply it.        |
| `mise run mysql`                      | Start the Cloud SQL proxy and open the MySQL client                    |
| `mise run down`                       | Stop this target's services, even after deleting its file              |
| `mise run reset-credentials`          | Delete CLI, application and Kubernetes credentials for **all targets** |

All targets share sign-in. You can also use `gcloud_login` and `gcloud_login_adc`
from any directory. Each target has its own kubeconfig in Docker, network, SQL
proxy, Adminer and report paths. Checkouts using the same target share its services.
For a cluster outside the target file, run
`gcloud container clusters get-credentials CLUSTER --location LOCATION` and
select it with `kubectl --context CONTEXT`.

## Docker limits

[run.sh](run.sh) starts host commands and `gcloud_dev` (Bash) through the same
[Compose launcher](compose.sh) as the tasks. Host commands mount the current
directory at its original path. Tasks mount this checkout's `gcp/` at `/workspace`.

- Use a Docker-shared directory other than `/` with no `:` in its path.
- Keep inputs and outputs under that directory. A write to `/tmp` or the container
  home fails, even if the command already created a cloud resource such as a key.
  This also prevents `gcloud compute ssh` from saving its SSH key.
- The host cannot reach forwarded ports or `kubectl proxy`. The image has no Helm
  for `kubectl kustomize --enable-helm` (`kk`).
- In a `while read` loop, use `gcloud services list --project "$project" </dev/null`
  so the launcher does not consume the remaining lines.
