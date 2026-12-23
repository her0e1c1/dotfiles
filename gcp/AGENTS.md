# Google Cloud operations

- Use the container-backed `gcloud`, `bq`, `kubectl` and `k9s` commands in `home/.local/bin/`. They read and save files only in the current directory. Pass `--project` explicitly when targeting the project in a target file. The host commands ignore `GCP_TARGET`.
- Inside a `while read` loop, add `</dev/null` to each of these commands. Otherwise the launcher reads the remaining lines and the loop stops after one pass.
- The sign-in is done by the user with `mise run login` and `mise run auth`, or the shell functions `gcloud_login` and `gcloud_login_adc`. Do not run them.
- `kubectl` and `k9s` share a kubeconfig in a Docker volume, not `~/.kube`. Fetch the credentials of a cluster with `gcloud container clusters get-credentials`.
- From `gcp/`, run Google Cloud scripts with `mise run sh scripts/<path>.sh`. Set `GCP_TARGET` explicitly or through the worktree’s `.envrc`. All checkouts read `~/.config/gcp/<target>.env`. Create that file with `mise run add-target <target>`, which ignores `GCP_TARGET`. Use the MySQL tasks for the SQL client and upgrade check.
