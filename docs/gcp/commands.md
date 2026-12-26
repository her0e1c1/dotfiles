# How the Google Cloud commands run

The launcher uses [compose.yaml](../../gcp/compose.yaml) alone. It mounts the current
directory at the same path, so run it from the directory containing your
files.
Tab completes the commands and flags of `gcloud` and the commands of `bq`, but not resource names.

The commands use the [target](targets.md) that you choose with the shell function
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
  or a k9s port forward opens. For `kubectl port-forward`, run `gcp port-forward`,
  which opens one local port on `127.0.0.1` of the host.
- It reads all of standard input, even when the command does not use it. Inside a
  `while read` loop, add `</dev/null` so that the loop keeps its remaining lines:

```bash
while read -r project; do
  gcloud services list --project "$project" </dev/null
done <projects.txt
```
