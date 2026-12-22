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
files. `gcloud` and `bq` use the active gcloud configuration, an explicit
`--project`, or `CLOUDSDK_CORE_PROJECT` and `CLOUDSDK_ACTIVE_CONFIG_NAME` from
the shell.

Sign in from any of those directories with the shell functions `gcloud_login`,
and `gcloud_login_adc` for application default credentials. They use the `gcloud`
that runs there. For the launcher, they save to the same Docker volume as
`mise run login` and `mise run auth`.

`kubectl` and `k9s` share one kubeconfig in a Docker volume. They do not use
`~/.kube` on the host. When `KUBECONFIG` is set, every command stops instead
of using the shared kubeconfig. Fetch the credentials of a cluster before you use them:

```bash
gcloud container clusters get-credentials CLUSTER --location LOCATION --project PROJECT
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

Run these tasks from `~/dotfiles/gcp`. The first `mise run bash` creates
`.env` with example values if the file is missing. Sign in yourself when needed.

| Command                          | Purpose                                                                  |
| -------------------------------- | ------------------------------------------------------------------------ |
| `mise run login`                 | Sign in to the CLI, including the host launcher                          |
| `mise run auth`                  | Set application default credentials for Cloud SQL                        |
| `mise run env`                   | Create `.env` from [.env.example](.env.example)                          |
| `mise run bash`                  | Open a temporary Google Cloud CLI shell                                  |
| `mise run gke`                   | Fetch credentials for the configured cluster                             |
| `mise run k9s`                   | Open k9s on that cluster, regardless of the current context              |
| `mise run gke-network --dry-run` | Preview the change to the GKE authorized networks                        |
| `mise run gke-network`           | Apply the change for the current public IP                               |
| `mise run mysql`                 | Start the Cloud SQL proxy and open the MySQL client                      |
| `mise run down`                  | Stop services and keep credentials                                       |
| `mise run reset-credentials`     | Stop services and delete the CLI, application and Kubernetes credentials |

Set the project and service values in `.env` before running operations.
[compose.sh](compose.sh) uses the targets in that file even if the shell
exports the same keys. Only the SQL tasks need the instance settings in
[compose.sql.yaml](compose.sql.yaml). The host commands keep their own defaults.
Run `mise tasks` to see the remaining commands.
