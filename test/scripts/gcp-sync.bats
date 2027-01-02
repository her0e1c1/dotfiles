#!/usr/bin/env bats

@test "gcp:sync ignores external uv project and environment paths" {
  repo="$BATS_TEST_DIRNAME/../.."
  cd "$BATS_TEST_TMPDIR" || return
  mkdir gcp
  cp "$repo"/mise.{toml,lock} .
  cp "$repo"/gcp/{pyproject.toml,uv.lock} gcp/
  cp -R gcp external
  "$repo/gcp/.venv/bin/python" -IB -m venv --without-pip external/.venv
  cp -R external before

  export MISE_TRUSTED_CONFIG_PATHS=$PWD MISE_STATE_DIR="$PWD/mise-state" MISE_OFFLINE=1 UV_OFFLINE=1
  export UV_PROJECT="$PWD/external" UV_PROJECT_ENVIRONMENT="$PWD/external/.venv"
  mise run gcp:sync

  diff -ru before external
  gcp/.venv/bin/python -IB -c 'import typer'
}
