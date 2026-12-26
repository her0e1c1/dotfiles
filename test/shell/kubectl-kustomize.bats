#!/usr/bin/env bats

# Test kubectl_kustomize with a stub kubectl. A render that fails partway must not reach the cluster.

# For run -<status>.
bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" STUB="$BATS_TEST_TMPDIR/stub"
  mkdir "$HOME" "$STUB"
}

# Runs the function with a kubectl that renders manifests.yaml. $1 and $2 are the exit statuses of
# kustomize and apply. /bin/bash is Bash 3.2 on macOS. A function wins over the kubectl that the
# profile puts on PATH, so no test reaches a cluster.
kustomize() {
  # shellcheck disable=SC2016
  KUSTOMIZE_STATUS=$1 APPLY_STATUS=$2 /bin/bash -c '
    kubectl() {
      echo "$*" >>"$STUB/calls"
      case $1 in
        kustomize)
          cat "$STUB/manifests.yaml"
          return "$KUSTOMIZE_STATUS"
          ;;
        apply)
          cat >"$STUB/applied.yaml"
          return "$APPLY_STATUS"
          ;;
      esac
    }
    . "$0" >/dev/null
    kubectl_kustomize "my overlay"
  ' "$BATS_TEST_DIRNAME/../../home/.config/shell/profile"
}

@test "kubectl_kustomize applies the rendered manifests once, byte for byte" {
  # The literal block keeps its trailing blank lines, so they are part of the value.
  printf 'kind: Example\nspec:\n  text: |+\n    100%% \\n\n\n\n' >"$STUB/manifests.yaml"
  kustomize 0 0
  cmp "$STUB/manifests.yaml" "$STUB/applied.yaml"
  diff -u <(printf '%s\n' "kustomize --enable-helm my overlay" "apply -f -") "$STUB/calls"
}

@test "kubectl_kustomize applies nothing when the render fails after partial output" {
  echo 'kind: Namespace' >"$STUB/manifests.yaml"
  run -42 kustomize 42 0
  diff -u <(echo "kustomize --enable-helm my overlay") "$STUB/calls"
}

@test "kubectl_kustomize returns the status of a failed apply" {
  echo 'kind: Namespace' >"$STUB/manifests.yaml"
  run -3 kustomize 0 3
}
