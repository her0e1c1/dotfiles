#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

load cli

setup() {
  setup_cli
  export HOME="$PWD/home" PATH="$PWD/bin:$PATH"
  export GCP_TARGET=dev
  targets="$HOME/.config/gcp"
  mkdir -p "$targets" bin
  printf '%s\n' 'export GOOGLE_CLOUD_PROJECT="shared-project"' 'LOCATION=us-central1' 'CLUSTER_NAME=worker' 'touch executed' >original
  printf 'MYSQL_PWD=demo-secret' >>original
  cp original "$targets/batch.env"
  echo GOOGLE_CLOUD_PROJECT=dev-project >"$targets/dev.env"
  cat >bin/fzf <<'SH'
#!/bin/bash
cat >listed
[[ -n ${CHOICE:-} ]] || exit 130
echo "$CHOICE"
SH
  chmod +x bin/fzf
}

@test "target copy privately duplicates the named file without interpreting or printing it" {
  umask 022
  chmod 644 "$targets/batch.env"
  run -0 --separate-stderr ./cli.sh target copy batch batch-2 </dev/null
  cmp original "$targets/batch-2.env"
  test -n "$(find "$targets/batch-2.env" -perm 0600 -print)"
  [[ $output == *'gcp use batch-2'* ]]
  [[ $output$stderr != *demo-secret* ]]
  [[ ! -e listed && ! -e executed ]]
  echo changed >"$targets/batch-2.env"
  cmp original "$targets/batch.env"
}

@test "target copy picks a source and prompts for the new name" {
  CHOICE="batch" run -0 --separate-stderr ./cli.sh target copy <<<new
  grep -E '^  batch +shared-project +us-central1 +worker$' listed
  run ! grep -F demo-secret listed
  cmp original "$targets/new.env"
}

@test "target copy with a source prompts only for the new name" {
  run -0 ./cli.sh target copy dev <<<dev_2
  test ! -e listed
  cmp "$targets/dev.env" "$targets/dev_2.env"
}

@test "target copy refuses existing names, including the source and dangling symlinks" {
  ln -s "$PWD/outside" "$targets/link.env"
  for name in batch dev link; do
    run -1 --separate-stderr ./cli.sh target copy batch "$name"
    [[ $stderr == *'already exists'* ]]
  done
  cmp original "$targets/batch.env"
  grep -Fx GOOGLE_CLOUD_PROJECT=dev-project "$targets/dev.env"
  test ! -e outside
}

@test "target copy rejects missing sources and unsafe names without writing" {
  run -1 ./cli.sh target copy missing new
  [[ $output == *"No target named 'missing'"* ]]
  run -2 ./cli.sh target copy ../gcp/batch new
  run -2 ./cli.sh target copy batch ../escaped
  run -2 ./cli.sh target copy batch <<<'bad name'
  run -2 ./cli.sh target copy batch <<<''
  [[ ! -e $targets/new.env && ! -e $targets/../escaped.env ]]
}

@test "target copy writes nothing on picker cancellation or EOF at the name prompt" {
  run -130 ./cli.sh target copy <<<new
  run -1 ./cli.sh target copy batch </dev/null
  diff -u <(printf '%s\n' batch.env dev.env) <(ls "$targets")
}
