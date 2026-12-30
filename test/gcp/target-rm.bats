#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  cd "$BATS_TEST_DIRNAME/../../gcp" || return
  cp mise.toml target.sh targets.sh target_env.py target_table.py table.py "$BATS_TEST_TMPDIR/"
  cd "$BATS_TEST_TMPDIR" || return
  export HOME="$PWD/home" MISE_TRUSTED_CONFIG_PATHS="$PWD" PATH="$PWD/bin:$PATH"
  export GCP_TARGET=dev
  targets="$HOME/.config/gcp"
  mkdir -p "$targets" bin
  echo GOOGLE_CLOUD_PROJECT=shared-project >"$targets/dev.env"
  cat >"$targets/batch.env" <<'ENV'
export GOOGLE_CLOUD_PROJECT="shared-project"
LOCATION=us-central1
CLUSTER_NAME=worker
MYSQL_PWD=demo-secret
touch executed
ENV
  printf '#!/bin/sh\ntouch "%s/launched"\nexit 99\n' "$PWD" | tee bin/docker bin/gcloud >run.sh
  cat >bin/fzf <<'SH'
#!/bin/bash
cat >listed
[[ -n ${CHOICE:-} ]] || exit 130
echo "$CHOICE"
SH
  chmod +x bin/* run.sh
}

@test "target rm previews the named local file and removes only that target on y" {
  CLOUDSDK_CORE_PROJECT=other-project run -0 --separate-stderr mise run target rm batch <<<y
  grep -F 'Target   batch' <<<"$stderr"
  grep -F 'Project  shared-project' <<<"$stderr"
  grep -F 'File     ~/.config/gcp/batch.env' <<<"$stderr"
  grep -F 'GCP_TARGET=batch gcp sql-down' <<<"$stderr"
  grep -F 'kubeconfig' <<<"$stderr"
  grep -F 'Remove this local target? [y/N]' <<<"$stderr"
  [[ $output$stderr != *demo-secret* ]]
  [[ ! -e listed && ! -e launched && ! -e executed ]]
  test ! -e "$targets/batch.env"
  grep -Fx 'GOOGLE_CLOUD_PROJECT=shared-project' "$targets/dev.env"
}

@test "target rm without a name offers the use picker and confirms the chosen target" {
  CHOICE="batch" run -0 --separate-stderr mise run target rm <<<Y
  grep -E '^  batch +shared-project +us-central1 +worker$' listed
  grep -E '^\* dev +shared-project +- +-$' listed
  run ! grep -F demo-secret listed
  test ! -e "$targets/batch.env"
  test -f "$targets/dev.env"
}

@test "target rm refuses the selected target by name or picker before confirmation" {
  run -2 --separate-stderr mise run target rm dev <<<y
  [[ $stderr == *'gcp use --unset'* && $stderr != *'[y/N]'* ]]
  CHOICE=dev run -2 --separate-stderr mise run target rm <<<y
  [[ $stderr == *'gcp use --unset'* && $stderr != *'[y/N]'* ]]
  test -f "$targets/dev.env"
}

@test "target rm keeps the file on Esc, EOF or any answer except y or Y" {
  run -130 --separate-stderr mise run target rm <<<y
  [[ $stderr != *'[y/N]'* ]]
  CHOICE="batch" run -1 --separate-stderr mise run target rm <<<n
  [[ $stderr == *'Remove this local target? [y/N]'* ]]
  test -f "$targets/batch.env"
  run -1 mise run target rm batch </dev/null
  for answer in '' n N yes ' y' invalid; do
    run -1 mise run target rm batch <<<"$answer"
    [[ $output == *'Cancelled'* ]] || return
  done
  grep -Fx MYSQL_PWD=demo-secret "$targets/batch.env"
}

@test "target rm rejects missing, unsafe and multiple names before confirmation" {
  run -1 --separate-stderr mise run target rm missing <<<y
  [[ $stderr == *"No target named 'missing'"* && $stderr != *'[y/N]'* ]]
  run -2 mise run target rm ../gcp/batch <<<y
  [[ $output == *'A target needs a name'* ]]
  run ! mise run target rm batch dev <<<y
  run ! mise run target rm batch --force <<<y
  test -f "$targets/batch.env"
  test -f "$targets/dev.env"
}

@test "target rm can remove an incomplete target with no selection" {
  touch "$targets/empty.env"
  GCP_TARGET='' run -0 --separate-stderr mise run target rm empty <<<y
  grep -F 'Project  -' <<<"$stderr"
  test ! -e "$targets/empty.env"
}

@test "target rm help describes local removal without launching the picker" {
  run -0 mise run target rm --help
  [[ $output == *'~/.config/gcp/<name>.env'*'target rm [name]'*'fzf'* ]]
  test ! -e listed
}
