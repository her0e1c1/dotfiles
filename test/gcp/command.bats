#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0
load cli

setup() {
  setup_cli
  gcp="$BATS_TEST_DIRNAME/../../home/.local/bin/gcp"
  export HOME="$BATS_TEST_TMPDIR/home" PATH="$BATS_TEST_TMPDIR/bin:$PATH"
  mkdir -p "$HOME/dotfiles" elsewhere bin
  ln -s "$PWD" "$HOME/dotfiles/gcp"
  for tool in mise docker fzf; do
    cat >"bin/$tool" <<'SH'
#!/bin/sh
touch "$HOME/unexpected"
exit 99
SH
    chmod +x "bin/$tool"
  done
  cat >run.sh <<'SH'
#!/bin/sh
touch "$HOME/unexpected"
pwd -P
printf '%s\n' "$@"
SH
  chmod +x run.sh
  cd elsewhere || return
}

@test "gcp runs from its own directory and passes each argument literally without mise" {
  run -0 --separate-stderr "$gcp" sql backup --description "release * \$v" --location=asia
  diff -u - <(echo "$output") <<EOF2
$(cd "$HOME/dotfiles/gcp" && pwd -P)
bash
container/mysql.sh
backup
--description=release * \$v
--location=asia
EOF2
}

@test "gcp disables Docker hints and preserves errors and the exit code" {
  printf '#!/bin/sh\nprintenv DOCKER_CLI_HINTS\necho "command failed" >&2\nexit 7\n' >"$HOME/dotfiles/gcp/run.sh"
  DOCKER_CLI_HINTS=true run -7 --separate-stderr "$gcp" gke auth
  [[ $output == false ]]
  grep -Fx 'command failed' <<<"$stderr"
}

@test "gcp rejects old commands, internal operations, task runner options and unrelated tasks" {
  for name in sql-proxy sql-backup sql-mysql-client sql-down sql-upgrade-check sql-adminer sql-schemaspy \
    login_adc reset-credentials gke-network port-forward build-trigger pubsub-listen test-gcp sync -C; do
    run -2 "$gcp" "$name"
  done
  run -2 "$gcp" trigger names run
  run -2 "$gcp" auth reset extra
  run -2 "$gcp" dev extra
  test ! -e "$HOME/unexpected"
}

@test "gcp without arguments lists only public commands" {
  run -0 --separate-stderr "$gcp"
  names=$(awk '/^  [a-z]/ {print $1}' <<<"$output" | sort)
  diff -u <(printf '%s\n' audit auth billing dev gke login pubsub resources setup sql status target trigger use) <(echo "$names")
  test ! -e "$HOME/unexpected"
}

@test "a misplaced option terminator cannot start a session or reset credentials" {
  run -2 "$gcp" -- dev
  run -2 "$gcp" auth -- reset
  run -2 "$gcp" auth reset --
  run -2 "$gcp" login --
  test ! -e "$HOME/unexpected"
}

@test "every command has local help before target lookup, tool invocation or sign-in" {
  export GCP_TARGET=missing
  for args in '' use target 'target list' 'target add' 'target copy' 'target edit' 'target rm' \
    status login auth 'auth reset' setup 'setup billing' 'setup resources' audit billing resources \
    gke 'gke auth' 'gke network' 'gke port-forward' sql 'sql proxy' 'sql mysql-client' 'sql adminer' \
    'sql schemaspy' 'sql backup' 'sql upgrade-check' 'sql down' trigger 'trigger list' 'trigger show' \
    'trigger run' pubsub 'pubsub listen' dev; do
    read -r -a words <<<"$args"
    run -0 --separate-stderr "$gcp" "${words[@]}" --help
    [[ $output == "Usage: gcp${args:+ $args}"* && -z $stderr ]] || return 1
    long=$output
    run -0 "$gcp" "${words[@]}" -h
    [[ $output == "$long" ]] || return 1
  done
  test ! -e "$HOME/unexpected"
}

@test "help stops incomplete commands before any external lookup" {
  for args in 'billing --month' 'resources --service' 'audit --since' 'pubsub listen topic' 'trigger run deploy --branch'; do
    read -r -a words <<<"$args"
    run -0 "$gcp" "${words[@]}" --help
    [[ $output == "Usage: gcp ${words[0]}"* ]] || return 1
  done
  test ! -e "$HOME/unexpected"
}

@test "missing Python environment gives a local setup command without invoking a tool" {
  unlink "$HOME/dotfiles/gcp/.venv"
  run -1 --separate-stderr "$gcp" --help
  [[ -z $output && $stderr == *'mise run gcp:sync'* ]]
  test ! -e "$HOME/unexpected"
}
