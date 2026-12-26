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

## Set up

With Docker and Compose running, sign in once on each machine. Add `--adc` if you use Cloud SQL.

```bash
gcp login
```

Add a target for each project, then choose it for the current shell:

```bash
gcp add-target dev --project my-project-id
gcp_use dev
```

To reach a cluster, fetch its credentials once for each target:

```bash
gcloud container clusters get-credentials CLUSTER --location LOCATION
kubectl get pods
```

`gcp` lists the tasks, and `gcp status` shows which setup step is missing.

## Docs

- [How the commands run](../docs/gcp/commands.md): targets, sign-in, kubeconfig and the limits of the launcher
- [Targets and tasks](../docs/gcp/targets.md)
- [Delete Cloud Storage objects or buckets](../docs/gcp/delete-cloud-storage.md)
