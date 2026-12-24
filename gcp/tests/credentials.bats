#!/usr/bin/env bats

# The tests run gcloud and kubectl, which write logs and settings. They must never reach the user's
# sign-in and kubeconfig.

@test "the tests run with scratch space in place of the sign-in and kubeconfig" {
  # shellcheck disable=SC2016
  run awk '$2 ~ /^\/(config\/gcloud|root\/\.kube)$/ { print $2, $3 }' /proc/mounts
  # /proc/mounts promises no order.
  diff -u <(printf '%s\n' '/config/gcloud tmpfs' '/root/.kube tmpfs') <(sort <<<"$output")
}
