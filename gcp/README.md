# Google Cloud

`mise run sync` links the [gcloud launcher](../home/.local/bin/gcloud) into
`~/.local/bin`. With Docker and Compose running, use it from any directory that
Docker can mount.
The first command pulls the pinned Google Cloud CLI image.

```bash
gcloud --version
gcloud config get-value project
```

The launcher uses [compose.yaml](compose.yaml) alone. It mounts the current
directory at the same path, so run it from the directory containing your
files. It uses the active gcloud configuration or an explicit `--project`.

The launcher has these limits:

- It cannot run in `/` or in a directory whose path contains `:`. On macOS, the
  directory must also be in Docker Desktop's file sharing list.
- It cannot read files outside the current directory.
- It reads all of standard input, even when `gcloud` does not use it. Inside a
  `while read` loop, add `</dev/null` so that the loop keeps its remaining lines:

```bash
while read -r project; do
  gcloud services list --project "$project" </dev/null
done <projects.txt
```

## Operations

Run these tasks from `~/dotfiles/gcp`. The first `mise run bash` creates
`.env` with example values if the file is missing. Sign in yourself when needed.

| Command                           | Purpose                                                                  |
| --------------------------------- | ------------------------------------------------------------------------ |
| `mise run login`                  | Sign in to the CLI, including the host launcher                          |
| `mise run auth`                   | Set application default credentials for Cloud SQL                        |
| `mise run env`                    | Create `.env` from [.env.example](.env.example)                          |
| `mise run bash`                   | Open a temporary Google Cloud CLI shell                                  |
| `mise run sh scripts/gke/auth.sh` | Fetch credentials for the configured cluster                             |
| `mise run mysql`                  | Start the Cloud SQL proxy and open the MySQL client                      |
| `mise run down`                   | Stop services and keep credentials                                       |
| `mise run reset-credentials`      | Stop services and delete the CLI, application and Kubernetes credentials |

Set the project and service values in `.env` before running operations.
[compose.override.yaml](compose.override.yaml) selects `GOOGLE_CLOUD_PROJECT`
for these tasks without changing the launcher's default project.
Run `mise tasks` to see the remaining commands.
