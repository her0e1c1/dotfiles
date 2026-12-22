#!/usr/bin/env bats

# The container is thrown away after each command, so a file saved outside its mounts would be lost.

# `run` takes an expected exit code since this version.
bats_require_minimum_version 1.5.0

@test "a command that saves to the container's home fails" {
  run ! gcloud auth configure-docker asia-northeast1-docker.pkg.dev --quiet
}

@test "a save outside the mounted directories fails" {
  for directory in /tmp /root /root/.config; do
    run ! touch "$directory/key.json"
  done
}
