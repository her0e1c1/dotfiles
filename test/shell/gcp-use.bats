#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

load gcp

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  export GCP_TARGET=old-dev LISTED="$BATS_TEST_TMPDIR/listed"
  unset CLOUDSDK_CORE_PROJECT
  repo="$BATS_TEST_DIRNAME/../.."
  mkdir -p "$HOME/.config/gcp" "$HOME/bin" "$HOME/dotfiles/gcp"
  copy_cli "$HOME/dotfiles/gcp"
  cat >"$HOME/bin/fzf" <<'SH'
#!/usr/bin/env bash
[[ " $* " == *' --header-lines=1 '* && " $* " == *' --select-1 '* && " $* " == *' --no-multi '* ]] || exit 2
[[ " $* " == *' --delimiter= + '* && " $* " == *' --accept-nth=2 '* ]] || exit 2
cat >"$LISTED"
[[ -n ${CHOICE-} ]] || exit 130
awk -F ' +' -v name="$CHOICE" 'NR > 1 && $2 == (name "") { print $2 }' "$LISTED"
SH
  chmod +x "$HOME/bin/fzf"
}

in_profile() {
  # shellcheck disable=SC2016
  /bin/bash -c '. "$0" >/dev/null; PATH="$HOME/bin:$PATH"; gcp "$@"; status=$?
    echo "after: ${GCP_TARGET-unset}"; exit "$status"' "$repo/home/.config/shell/profile" "$@"
}

add_targets() {
  local name
  for name; do
    echo "MYSQL_PWD=secret" >"$HOME/.config/gcp/$name.env"
  done
}

@test "gcp use shows projects, locations and clusters, marks the current target and exports only the chosen name" {
  add_targets batch empty old-dev
  cat >>"$HOME/.config/gcp/old-dev.env" <<'ENV'
GOOGLE_CLOUD_PROJECT=demo-project
LOCATION=asia-northeast1-a
CLUSTER_NAME=main
ENV
  cat >>"$HOME/.config/gcp/batch.env" <<'ENV'
export GOOGLE_CLOUD_PROJECT='demo-project'
LOCATION=us-central1
CLUSTER_NAME=previous
CLUSTER_NAME="worker" # active
touch executed
ENV
  CHOICE="batch" run -0 --separate-stderr in_profile use
  diff -u - "$LISTED" <<'EOF'
  NAME     PROJECT       LOCATION           CLUSTER
  batch    demo-project  us-central1        worker
  empty    -             -                  -
* old-dev  demo-project  asia-northeast1-a  main
EOF
  diff -u <(printf '%s\n' GCP_TARGET=batch 'after: batch') <(echo "$output")
  [[ -z $stderr ]]
  test ! -e "$HOME/dotfiles/gcp/executed"
  CHOICE=old-dev run -0 --separate-stderr in_profile use
  [[ $output == $'GCP_TARGET=old-dev\nafter: old-dev' ]]
}

@test "gcp use marks only the exact name and skips filenames that split into multiple fields" {
  add_targets 01 1 '1 copy'
  GCP_TARGET=01 CHOICE=1 run -0 --separate-stderr in_profile use
  diff -u - "$LISTED" <<'EOF'
  NAME  PROJECT  LOCATION  CLUSTER
* 01    -        -         -
  1     -        -         -
EOF
  [[ $output == $'GCP_TARGET=1\nafter: 1' ]]
}

@test "gcp use keeps the current target when the shell overrides the chosen project" {
  add_targets foo-dev empty
  printf "GOOGLE_CLOUD_PROJECT='demo-dev'  \r\n" >>"$HOME/.config/gcp/foo-dev.env"
  export CLOUDSDK_CORE_PROJECT=demo-prod CHOICE=foo-dev
  run -2 --separate-stderr in_profile use
  [[ $output == 'after: old-dev' ]]
  [[ $stderr == *foo-dev*demo-dev*demo-prod*'unset CLOUDSDK_CORE_PROJECT'* ]]
  run -2 --separate-stderr in_profile use foo-dev
  [[ $output == 'after: old-dev' ]]
  [[ $stderr == *foo-dev*demo-dev*demo-prod*'unset CLOUDSDK_CORE_PROJECT'* ]]
  run -2 --separate-stderr in_profile use empty
  [[ $output == 'after: old-dev' ]]
  [[ $stderr == *'GOOGLE_CLOUD_PROJECT=<unset>'*demo-prod* ]]
  run -0 --separate-stderr in_profile use --unset
  [[ $output == *'after: unset' ]]
  CLOUDSDK_CORE_PROJECT=demo-dev run -0 --separate-stderr in_profile use foo-dev
  [[ $output == *'after: foo-dev' ]]
  [[ -z $stderr ]]
}

@test "gcp use keeps the current target when the choice is cancelled" {
  add_targets foo-dev foo-prod
  run -130 --separate-stderr in_profile use
  [[ $output == 'after: old-dev' ]]
}

@test "gcp use says how to add a target when there is none" {
  run -1 --separate-stderr in_profile use
  [[ $output == 'after: old-dev' ]]
  [[ $stderr == *"gcp target add"* ]]
  [[ ! -e $LISTED ]]
}

@test "gcp use NAME exports that target without asking" {
  add_targets foo-dev foo-prod
  run -0 --separate-stderr in_profile use foo-prod
  diff -u <(printf '%s\n' GCP_TARGET=foo-prod 'after: foo-prod') <(echo "$output")
  [[ -z $stderr ]]
  [[ ! -e $LISTED ]]
}

@test "gcp use NAME keeps the current target and lists the targets when NAME is not one" {
  add_targets foo-dev foo-prod
  for name in foo prod; do
    run -1 --separate-stderr in_profile use "$name"
    [[ $output == 'after: old-dev' ]] || return
    [[ $stderr == *"No target named '$name'. Targets: foo-dev foo-prod"* ]] || return
  done
}

@test "gcp use rejects a name that no target can have" {
  add_targets foo-dev foo-prod
  for name in ../gcp/foo-dev 'foo-*' - '' $'foo-dev\nfoo-prod'; do
    run -2 --separate-stderr in_profile use "$name"
    [[ $output == 'after: old-dev' ]] || return
    [[ $stderr == *"A target needs a name"* ]] || return
  done
  [[ ! -e $LISTED ]]
}

@test "gcp use --unset clears the target, even when there is none to choose" {
  run -0 --separate-stderr in_profile use --unset
  diff -u <(printf '%s\n' 'GCP_TARGET is unset' 'after: unset') <(echo "$output")
}

@test "gcp use rejects --unset with a name and keeps the current target" {
  add_targets foo-dev
  run -2 --separate-stderr in_profile use foo-dev --unset
  [[ $output == 'after: old-dev' ]]
  [[ $stderr == *"not both"* ]]
}

@test "gcp use shows help unchanged and keeps the current target" {
  add_targets foo-dev
  help=$("$HOME/dotfiles/gcp/bin/gcp" use --help)
  [[ $help == 'Usage: gcp use'* ]]
  for args in --help -h -hh 'foo-dev --help' '--unset -hh'; do
    # shellcheck disable=SC2086
    run -0 --separate-stderr in_profile use $args
    [[ $output == "$help"$'\nafter: old-dev' && -z $stderr ]] || return
  done
}

@test "gcp use ignores empty output without an explicit --unset" {
  printf '#!/bin/sh\nexit 0\n' >"$HOME/dotfiles/gcp/bin/gcp"
  run -0 --separate-stderr in_profile use
  [[ $output == 'after: old-dev' ]]
}

@test "without the shell function, gcp use prints only the name" {
  add_targets foo-dev
  run -0 --separate-stderr "$HOME/dotfiles/gcp/bin/gcp" use foo-dev
  [[ $output == foo-dev ]]
  [[ -z $stderr ]]
  run -0 --separate-stderr "$HOME/dotfiles/gcp/bin/gcp" use --unset
  [[ -z $output$stderr ]]
}

@test "gcp passes arguments, input and exit status through to other commands" {
  echo "GOOGLE_CLOUD_PROJECT=demo-project" >"$HOME/.config/gcp/old-dev.env"
  stub_cloud
  printf '#!/bin/sh\nprintf "%%s\\n" "$@"\ncat\nexit 7\n' >"$BATS_TEST_TMPDIR/cloud"
  chmod +x "$BATS_TEST_TMPDIR/cloud"
  run -7 --separate-stderr in_profile gke port-forward 'svc/my resource' 8080:80 <<<typed
  diff -u - <(echo "$output") <<'EOF'
kubectl
port-forward
--address
0.0.0.0
svc/my resource
8080:80
typed
after: old-dev
EOF
}
