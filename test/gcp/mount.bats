#!/usr/bin/env bats
# Docker runs on the host. The container runs every file without this tag.
# bats file_tags=host

# Check which directory the launcher mounts. A stub docker prints the arguments it receives, so only
# the last test starts a container, and no test reaches Google Cloud.

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  run_sh="$BATS_TEST_DIRNAME/../../gcp/run.sh"
  export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}" HOME="$BATS_TEST_TMPDIR/home"
  # Keep a repository that holds the test directory out of the tests.
  export GIT_CEILING_DIRECTORIES="$BATS_TEST_TMPDIR"
  unset GCP_TARGET KUBECONFIG
  mkdir -p "$HOME" "$BATS_TEST_TMPDIR/bin"
  # Prints the mounted directory and the working directory of `run -v <mount> -w <dir>`.
  # shellcheck disable=SC2016
  printf '#!/bin/sh\nwhile [ "$1" != -v ]; do shift; done\necho "$2"\necho "$4"\n' >"$BATS_TEST_TMPDIR/bin/docker"
  chmod +x "$BATS_TEST_TMPDIR/bin/docker"
}

# Creates a repository with a Kustomize base and an overlay beside it that names it as ../base.
make_repo() {
  mkdir -p "$1/k8s/base" "$1/k8s/my prod"
  git -C "$1" init -q
  printf 'resources:\n  - configmap.yaml\n' >"$1/k8s/base/kustomization.yaml"
  printf 'apiVersion: v1\nkind: ConfigMap\nmetadata:\n  name: from-base\n' >"$1/k8s/base/configmap.yaml"
  printf 'resources:\n  - ../base\nnamePrefix: prod-\n' >"$1/k8s/my prod/kustomization.yaml"
}

# Runs the launcher with the stub docker and compares the mount and the working directory.
expect_mount() {
  PATH="$BATS_TEST_TMPDIR/bin:$PATH" run -0 --separate-stderr "$run_sh" kubectl kustomize .
  diff -u <(printf '%s:%s\n%s\n' "$1" "$1" "$2") <(echo "$output")
}

@test "inside a Git work tree, the launcher mounts its top level and stays in the current directory" {
  make_repo "$BATS_TEST_TMPDIR/repo"
  cd "$BATS_TEST_TMPDIR/repo/k8s/my prod"
  expect_mount "$BATS_TEST_TMPDIR/repo" "$PWD"
}

@test "outside a Git work tree, the launcher mounts the current directory alone" {
  mkdir -p "$BATS_TEST_TMPDIR/plain/sub"
  cd "$BATS_TEST_TMPDIR/plain/sub"
  expect_mount "$PWD" "$PWD"
}

@test "the launcher keeps the linked path that the shell uses" {
  make_repo "$BATS_TEST_TMPDIR/repo"
  ln -s repo "$BATS_TEST_TMPDIR/link"
  cd "$BATS_TEST_TMPDIR/link/k8s/my prod"
  expect_mount "$BATS_TEST_TMPDIR/link" "$PWD"
}

@test "through a link from outside the work tree, the launcher uses the resolved paths" {
  make_repo "$BATS_TEST_TMPDIR/repo"
  ln -s repo/k8s "$BATS_TEST_TMPDIR/shortcut"
  cd "$BATS_TEST_TMPDIR/shortcut/my prod"
  expect_mount "$(cd "$BATS_TEST_TMPDIR/repo" && pwd -P)" "$(pwd -P)"
}

@test "the launcher never mounts a work tree that holds ~/.config/gcp" {
  make_repo "$HOME"
  mkdir -p "$HOME/.config/gcp"
  cd "$HOME/k8s/my prod"
  expect_mount "$PWD" "$PWD"
}

@test "kubectl kustomize in an overlay renders the base in the parent directory" {
  make_repo "$BATS_TEST_TMPDIR/repo"
  cd "$BATS_TEST_TMPDIR/repo/k8s/my prod"
  run -0 --separate-stderr "$run_sh" kubectl kustomize .
  grep -Fx '  name: prod-from-base' <<<"$output"
}
