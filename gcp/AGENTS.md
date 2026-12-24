# Google Cloud operations

- Use the container-backed `gcloud`, `bq`, `kubectl` and `k9s` commands in `home/.local/bin/`. They read and save files only in the current directory. They use the project and kubeconfig of `GCP_TARGET`. Without it, they have no project and no cluster, so set it explicitly on each command or pass `--project`.
- Inside a `while read` loop, add `</dev/null` to each of these commands. Otherwise the launcher reads the remaining lines and the loop stops after one pass.
- The sign-in is done by the user with the shell functions `gcloud_login` and `gcloud_login_adc`. Do not run them.
- `kubectl` and `k9s` use one kubeconfig for each target in a Docker volume, not `~/.kube`. Fetch the credentials of a cluster with `mise run gke` or `gcloud container clusters get-credentials`.
- From `gcp/`, run the scripts with their tasks: `mise run sql-backup`, `build-trigger <trigger>`, `pubsub-listen <topic>`. Run any other script with `./run.sh bash <file>`. Set `GCP_TARGET` explicitly or through the worktree’s `.envrc`. All checkouts read `~/.config/gcp/<target>.env`. Create that file with `mise run add-target <target>`, which ignores `GCP_TARGET`. Use the tasks `sql-mysql` and `sql-upgrade-check` for the SQL client and upgrade check.
