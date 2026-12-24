# Google Cloud commands

`gcp start` opens Bash with `gcloud`, `bq`, `kubectl` and `k9s` of `gcp/bin` on
PATH. They run in Docker from any directory. Each one passes its name and
arguments to `gcp/run.sh`, which mounts the current directory and keeps the
sign-in and the kubeconfig in Docker volumes.

## Sub-features

- `gcp.commands`: the four commands start from a directory outside the checkout.
- `gcp.config`: settings that `gcloud` and `kubectl` write are there for the
  next command.
- `gcp.cwd`: the commands read files in the current directory, including names
  with spaces, and standard input. A save outside it fails.
- `gcp.isolation`: a `.env` in the current directory and an exported
  `COMPOSE_PROJECT_NAME` change nothing.
- `gcp.target`: `GCP_TARGET` selects the project and the kubeconfig. Without it,
  a saved project is not used. An exported project wins, and every command stops
  when `KUBECONFIG` is set.

## How to get to it (user POV)

- Run `gcp start [target]`, then type `gcloud`, `bq`, `kubectl` or `k9s`. `k`,
  `ka` and `kk` are aliases that use `kubectl`. `exit` ends the session.
- In the session, sign in with the shell function `gcloud_login`.

## Driving it with verify.sh

Preconditions: a run from `$v launch`. `gcp` runs a Bash command on the host with
the checkout's `gcp/bin` on PATH, where the launchers find a run-scoped Compose
project. Every call starts in the same scratch directory, so files stay between
calls. The first call pulls the pinned images, which take about 3.5 GB.

- **Commands:** each call prints a version and `[exit 0]`.

  ```sh
  $v gcp "$RUN" 'gcloud version && bq version && kubectl version --client && k9s version'
  ```

- **Settings persist for their target:** the second call prints `smoke-project` and
  `smoke-context`. The third hides `leftover-project`, names `gcp_use`, and fails.

  ```sh
  $v gcp "$RUN" 'mkdir -p ~/.config/gcp && echo GOOGLE_CLOUD_PROJECT=smoke-project > ~/.config/gcp/smoke.env &&
    export GCP_TARGET=smoke && gcloud config set core/project leftover-project &&
    kubectl config set-context smoke-context && kubectl config use-context smoke-context'
  $v gcp "$RUN" 'export GCP_TARGET=smoke; gcloud config get-value core/project && kubectl config current-context'
  $v gcp "$RUN" 'gcloud config get-value core/project || kubectl config current-context'
  ```

- **Current directory and standard input:** expect `yes`, then `pipe-project`.

  ```sh
  $v gcp "$RUN" 'mkdir -p "my files" && cd "my files" &&
    printf "%s\n" "apiVersion: v1" "kind: ConfigMap" "metadata: {name: smoke}" > "my config.yaml" &&
    kubectl label --local -f "my config.yaml" smoke=yes -o jsonpath="{.metadata.labels.smoke}{\"\n\"}" &&
    echo "--project: pipe-project" | gcloud config get-value core/project --flags-file=/dev/stdin'
  ```

- **Saves outside the current directory:** the command fails, because the
  container that would hold the file is thrown away. Expect a non-zero exit.

  ```sh
  $v gcp "$RUN" 'gcloud auth configure-docker asia-northeast1-docker.pkg.dev --quiet'
  ```

- **Caller's Compose settings:** after the settings check, expect
  `smoke-project` again.

  ```sh
  $v gcp "$RUN" 'printf "COMPOSE_PROJECT_NAME=wrong\nCOMPOSE_FILE=missing.yaml\n" > .env &&
    GCP_TARGET=smoke COMPOSE_PROJECT_NAME=other gcloud config get-value core/project'
  ```

- **Target chosen in the shell:** expect `staging`, then an error that names
  `--kubeconfig` and `[exit 2]`.

  ```sh
  $v gcp "$RUN" 'CLOUDSDK_CORE_PROJECT=staging gcloud config get-value core/project &&
    KUBECONFIG="$PWD/staging.yaml" kubectl config current-context'
  ```

- **The user's volumes stay untouched:** the run's volumes are the only new
  ones in `docker volume ls`. They are named after the run's container.

## Gotchas

- Never run the launchers on the host without `$v gcp`. They use the
  `gcloud_config` and `kube_config` volumes, which hold the user's
  sign-in and kubeconfig.
- The run has no sign-in. Report commands that reach a project or a cluster as
  unverified, and do not sign in for them.
- `gcp` has no terminal, so it does not cover the k9s screen. The run's
  container has no Docker, so the commands fail when typed after `$v term`.
- The `mise run` tasks in `gcp/`, `gcp start` included, are not covered.
  `.github/workflows/gcp.yaml` tests them with stub commands.
- `cleanup` keeps the pulled images, which the user's own commands share.
