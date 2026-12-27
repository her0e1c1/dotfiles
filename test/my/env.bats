#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE DOCKER_HOST DOCKER_CONTEXT
  unset GCP_TARGET KUBECONFIG CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME
  export HOME="$BATS_TEST_TMPDIR/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  mkdir -p "$HOME/.config/gcp" "$HOME/.config/shell" "$HOME/bin" "$BATS_TEST_TMPDIR/work tree"
  ln -s "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" "$HOME/.config/shell/profile"
  cd -P "$BATS_TEST_TMPDIR/work tree" || return
  export calls="$BATS_TEST_TMPDIR/calls"
  cat >"$HOME/.config/gcp/site.toml" <<'ENV'
project = "demo-project"
sql.password = "secret"
sql.user = "$(touch unexpected)"
ENV
  cat >"$HOME/bin/mise" <<'SH'
#!/bin/bash
echo "mise $*" >>"$calls"
[[ -z $unavailable ]] || exit 1
echo "$configs"
SH
  export configs='[{"path":"/work tree/mise.toml","tools":["secret"]},{"path":"/global.toml"}]'
  cat >"$HOME/bin/docker" <<'SH'
#!/bin/bash
echo "docker $*" >>"$calls"
[[ -z $unavailable ]] || exit 1
echo "${DOCKER_CONTEXT:-desktop-linux}"
SH
  cat >"$HOME/bin/kubectl" <<'SH'
#!/bin/bash
echo "kubectl $*" >>"$calls"
if read -r line; then echo "consumed input" >>"$calls"; fi
echo secret >&2
[[ -z $unavailable ]] || exit 1
echo gke-demo
SH
  chmod +x "$HOME/bin/"*
}

report() {
  # shellcheck disable=SC2016
  /bin/bash -c 'source "$0" || exit
    PATH="$HOME/bin:$PATH"
    my env "$@"' "$HOME/.config/shell/profile" "$@"
}

@test "my env prints each row before it probes the next tool" {
  cat >"$HOME/bin/docker" <<'SH'
#!/bin/bash
cp "$HOME/rows" "$HOME/rows-before-docker"
echo desktop-linux
SH
  report "$@" >"$HOME/rows"
  [[ $(<"$HOME/rows-before-docker") == 'mise '*$'\nGit '* ]]
}

@test "my env shows the current worktree and selected target without evaluating the target file" {
  git init -q -b feature
  git remote add origin https://user:secret@example.invalid/project
  local root=$PWD
  mkdir nested
  cd nested || return
  GCP_TARGET=site run -0 report <<<"keep this input"
  diff -u - <(echo "$output") <<EOF
mise     /work tree/mise.toml, /global.toml
Git      $root (feature)
Docker   desktop-linux
GCP      target=site project=demo-project
kubectl  gke-demo
EOF
  [[ ! -e unexpected ]]
  diff -u <(printf '%s\n' 'mise config ls --json' 'docker context show' 'kubectl config current-context') "$calls"
}

@test "my env shows a detached commit and a saved gcloud configuration without a target" {
  git init -q -b main
  git -c user.name=test -c user.email=test@example.org commit -qm init --allow-empty
  git switch -q --detach
  CLOUDSDK_ACTIVE_CONFIG_NAME=local run -0 report
  [[ ${lines[1]} == "Git      $PWD (detached $(git rev-parse --short HEAD))" ]]
  [[ ${lines[3]} == "GCP      target=none config=local" ]]
  [[ ${lines[4]} == "kubectl  no target" ]]
  run -1 grep -q kubectl "$calls"
}

@test "my env reports overrides without exposing a host URI or a kubeconfig path" {
  export GCP_TARGET=site CLOUDSDK_CORE_PROJECT=other-project KUBECONFIG=/secret
  export DOCKER_HOST=ssh://user:secret@example.invalid
  run -0 report
  [[ ${lines[1]} == "Git      no worktree" ]]
  [[ ${lines[2]} == "Docker   DOCKER_HOST override" ]]
  [[ ${lines[3]} == "GCP      target=site project=other-project (CLOUDSDK_CORE_PROJECT)" ]]
  [[ ${lines[4]} == "kubectl  blocked (KUBECONFIG set)" ]]
  [[ $output != *secret* ]]
  DOCKER_CONTEXT=remote run -0 report
  [[ ${lines[2]} == "Docker   remote" ]]
  run -1 grep -q kubectl "$calls"
}

@test "my env skips kubectl when a target is absent, invalid, missing or incomplete" {
  run -0 report
  [[ ${lines[3]} == "GCP      target=none project=none" ]]
  GCP_TARGET=../secret run -0 report
  [[ ${lines[3]} == "GCP      invalid target" ]]
  GCP_TARGET=missing run -0 report
  [[ ${lines[4]} == "kubectl  blocked (missing target file)" ]]
  echo 'sql.password = "secret"' >"$HOME/.config/gcp/site.toml"
  GCP_TARGET=site run -0 report
  [[ ${lines[3]} == "GCP      target=site project=unset" ]]
  [[ ${lines[4]} == "kubectl  blocked (project unset)" ]]
  run -1 grep -q kubectl "$calls"
}

@test "my env blocks malformed TOML without exposing SQL credentials" {
  echo 'sql.password = "demo-secret' >"$HOME/.config/gcp/site.toml"
  GCP_TARGET=site run -0 report
  [[ ${lines[4]} == "kubectl  blocked (invalid target file)" ]]
  [[ $output != *demo-secret* ]]
  run -1 grep -q kubectl "$calls"
}

@test "my env keeps the remaining rows when tools fail" {
  unavailable=1 GCP_TARGET=site run -0 report
  [[ ${lines[0]} == "mise     unavailable" ]]
  [[ ${lines[2]} == "Docker   unavailable" ]]
  [[ ${lines[3]} == "GCP      target=site project=demo-project" ]]
  [[ ${lines[4]} == "kubectl  unavailable" ]]
}

@test "my env distinguishes no mise configs from unreadable JSON without printing the response" {
  configs='[]' run -0 report
  [[ ${lines[0]} == "mise     none" ]]
  configs='secret' run -0 report
  [[ ${lines[0]} == "mise     unavailable" && $output != *secret* ]]
}

@test "my env rejects arguments before inspecting the environment" {
  run -2 report extra
  [[ $output == 'Error: unknown command "extra" for "my env"'* ]]
  [[ ! -e $calls ]]
}
