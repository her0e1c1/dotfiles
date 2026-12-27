#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
  export PATH="$BATS_TEST_TMPDIR:$PATH"
  cat >"$BATS_TEST_TMPDIR/docker" <<'SH'
#!/bin/bash
printf '[%s]\n' "$@" >&2
if [[ $1 == ps ]]; then
  [[ -n $no_containers ]] || printf '%s\n' web db
  exit "${list_status:-0}"
fi
exit "${exec_status:-0}"
SH
  cat >"$BATS_TEST_TMPDIR/fzf" <<'SH'
#!/bin/bash
printf '[%s]\n' "$@" >&2
cat >&2
echo db
exit "${picker_status:-0}"
SH
  chmod +x "$BATS_TEST_TMPDIR/docker" "$BATS_TEST_TMPDIR/fzf"
}

@test "my docker shell picks a running container and starts sh with the detach keys" {
  exec_status=7 run -7 "$my" docker shell
  [[ $output == $'[ps]\n[--format]\n[{{.Names}}]\n[--prompt]\n[Docker > ]\nweb\ndb\n[exec]\n[--detach-keys]\n[ctrl-q,q]\n[-it]\n[db]\n[sh]' ]]
}

@test "my docker shell skips exec on cancellation and propagates listing failures" {
  picker_status=130 run -0 "$my" docker shell
  [[ $output != *'[exec]'* ]]
  list_status=1 run -1 "$my" docker shell
  [[ $output != *'[--prompt]'* && $output != *'[exec]'* ]]
}

@test "my docker shell returns without a picker when no containers are running" {
  no_containers=1 run -0 "$my" docker shell
  [[ $output == $'[ps]\n[--format]\n[{{.Names}}]' ]]
}
