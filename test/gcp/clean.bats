#!/usr/bin/env bats
# bats file_tags=host

# Run the installed command against a disposable checkout. Only the stub can remove volumes.
bats_require_minimum_version 1.5.0

setup() {
  gcp="$BATS_TEST_DIRNAME/../../home/.local/bin/gcp"
  export MISE_DATA_DIR="${MISE_DATA_DIR:-$HOME/.local/share/mise}"
  export HOME="$BATS_TEST_TMPDIR/home" MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  mkdir -p "$HOME/dotfiles/gcp" "$HOME/bin"
  cp "$BATS_TEST_DIRNAME/../../gcp/mise.toml" "$HOME/dotfiles/gcp/"
  export PATH="$HOME/bin:$PATH"
  unset GCP_TARGET
  # Docker filters out other projects, other volume labels and volumes in use.
  cat >"$HOME/bin/docker" <<'SH'
#!/bin/sh
list='volume ls --quiet --filter label=com.docker.compose.project=dev-gcp'
unused="$list --filter dangling=true --filter label=com.docker.compose.volume"
case "$*" in
  "$list") echo "$PROJECT_VOLUMES" ;;
  "$unused=gcloud_config") echo "$UNUSED_GCLOUD" ;;
  "$unused=kube_config") echo "$UNUSED_KUBE" ;;
  "volume rm "*) echo "$3" >>"$HOME/removed"; exit "${REMOVE_STATUS:-0}" ;;
  *) echo "Unexpected Docker command: $*" >&2; exit 99 ;;
esac
SH
  chmod +x "$HOME/bin/docker"
  export UNUSED_GCLOUD=$'dev-gcp-gcloud\ngcloud_config\ndev-gcp-gcloud-copy'
  export UNUSED_KUBE=$'dev-gcp_kube_config\nkube_config'
  export PROJECT_VOLUMES="$UNUSED_GCLOUD"$'\n'"$UNUSED_KUBE"
}

@test "clean previews and deletes only the two old names without a target" {
  run -0 --separate-stderr "$gcp" clean --dry-run
  test ! -e "$HOME/removed"
  printf '%s\n' dev-gcp-gcloud dev-gcp_kube_config >"$HOME/expected"
  diff -u "$HOME/expected" <(echo "$output")
  run -0 "$gcp" clean
  diff -u "$HOME/expected" "$HOME/removed"
}

@test "clean skips a referenced volume and keeps the old sign-in if its replacement is missing" {
  export PROJECT_VOLUMES=$'dev-gcp-gcloud\ndev-gcp_kube_config\nkube_config'
  export UNUSED_GCLOUD=dev-gcp-gcloud UNUSED_KUBE=kube_config
  run -0 "$gcp" clean
  grep -F 'Keeping dev-gcp-gcloud because gcloud_config is missing' <<<"$output"
  test ! -e "$HOME/removed"
}

@test "clean removes a single leftover and succeeds again with none" {
  export UNUSED_KUBE=kube_config
  run -0 "$gcp" clean
  export UNUSED_GCLOUD=gcloud_config
  run -0 "$gcp" clean
  diff -u <(echo dev-gcp-gcloud) "$HOME/removed"
}

@test "clean reports a Docker failure instead of ignoring it" {
  REMOVE_STATUS=1 run -1 "$gcp" clean
  diff -u <(echo dev-gcp-gcloud) "$HOME/removed"
}
