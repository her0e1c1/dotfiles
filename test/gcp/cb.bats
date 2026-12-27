#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  cp "$BATS_TEST_DIRNAME/../../gcp/"{mise.toml,target.sh,config.sh,cb.sh} "$BATS_TEST_TMPDIR/"
  cd -- "$BATS_TEST_TMPDIR" || return
  export HOME="$PWD/home" MISE_TRUSTED_CONFIG_PATHS="$PWD" GCP_TARGET=dev
  unset CLOUDSDK_CORE_PROJECT
  mkdir -p "$HOME/.config/gcp" bin
  export PATH="$PWD/bin:$PATH"
  target="$HOME/.config/gcp/dev.toml"
  cat >"$target" <<'TOML'
project = "demo-project"
location = "asia-northeast1"
sql.password = "secret"

[cb.worker]
trigger = "deploy"
branch = "main"
substitutions = { _SERVICE = "worker" }

[cb.api]
trigger = "deploy"
branch = "main"
substitutions = { _SERVICE = "api", _LABEL = "one, two $(touch executed)" }
TOML
  cat >run.sh <<'SH'
#!/bin/sh
printf '%s\n' "$@" >calls
exit "${BUILD_EXIT:-0}"
SH
  cat >bin/fzf <<'SH'
#!/bin/sh
cat >choices
test -n "$CHOICE" || exit 130
echo "$CHOICE"
SH
  chmod +x run.sh bin/fzf
}

@test "cb trigger uses the current preset and passes each argument literally" {
  run -0 mise run cb trigger api --branch feature/api
  diff -u - calls <<'EOF'
bash
scripts/cloudbuild/trigger.sh
deploy
demo-project
asia-northeast1
--branch=feature/api
--substitutions=^|^_LABEL=one, two $(touch executed)|_SERVICE=api
EOF
  test ! -e executed
  test ! -e choices
  sed -i.bak 's/main/release/g' "$target"
  BUILD_EXIT=7 run -7 mise run cb trigger worker
  grep -Fx -- '--branch=release' calls
}

@test "cb trigger previews the selected revision without running the launcher" {
  run -0 --separate-stderr mise run cb trigger worker --dry-run
  grep -Fx "gcloud builds triggers run deploy '--project=demo-project' '--region=asia-northeast1' '--branch=main' '--substitutions=_SERVICE=worker'" <<<"$output"
  [[ $output$stderr != *secret* ]]
  test ! -e calls
}

@test "cb trigger asks fzf when no name is given and respects cancellation" {
  run -130 mise run cb trigger
  test ! -e calls
  diff -u <(printf '%s\n' api worker) choices
  CHOICE=worker run -0 mise run cb trigger
  grep -Fx -- '--substitutions=_SERVICE=worker' calls
}

@test "cb trigger refuses invalid actions, unknown presets and project overrides" {
  run ! mise run cb run api
  run ! mise run cb trigger missing
  grep -F 'unknown Cloud Build preset' <<<"$output"
  run ! mise run cb trigger worker --branch ''
  CLOUDSDK_CORE_PROJECT=other-project run ! mise run cb trigger worker
  grep -F 'CLOUDSDK_CORE_PROJECT' <<<"$output"
  test ! -e calls
}

@test "cb trigger requires a target, location and at least one preset" {
  GCP_TARGET='' run ! mise run cb trigger worker
  echo 'project = "demo-project"' >"$target"
  run ! mise run cb trigger
  grep -F location <<<"$output"
  echo 'location = "global"' >>"$target"
  run ! mise run cb trigger
  grep -F 'no Cloud Build presets' <<<"$output"
  test ! -e choices
  test ! -e calls
}

@test "cb trigger handles tags, commits and punctuation in substitutions" {
  cat >>"$target" <<'TOML'
[cb.tagged]
trigger = "deploy"
tag = "v1"
substitutions = { _SERVICE = "api", _LIST = "a,b|c:" }
[cb.pinned]
trigger = "deploy"
sha = "1234567"
TOML
  run -0 mise run cb trigger tagged
  grep -Fx -- '--tag=v1' calls
  grep -Fx -- '--substitutions=^:|^_LIST=a,b|c::|_SERVICE=api' calls
  run -0 mise run cb trigger pinned
  grep -Fx -- '--sha=1234567' calls
  run -0 mise run cb trigger pinned --branch hotfix
  grep -Fx -- '--branch=hotfix' calls
  run ! grep -F -- '--sha=' calls
}

@test "cb trigger rejects ambiguous revisions and triggers outside the selected project" {
  cat >>"$target" <<'TOML'
[cb.ambiguous]
trigger = "deploy"
branch = "main"
tag = "v1"
[cb.elsewhere]
trigger = "projects/another/locations/global/triggers/deploy"
[cb.option]
trigger = "--project=another"
TOML
  for name in ambiguous elsewhere option; do
    run ! mise run cb trigger "$name"
    test ! -e calls
  done
}
