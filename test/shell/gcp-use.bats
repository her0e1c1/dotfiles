#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export MISE_DATA_DIR="${MISE_DATA_DIR:-$HOME/.local/share/mise}"
  export HOME="$BATS_TEST_TMPDIR/home" MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  export GCP_TARGET=old-dev LISTED="$BATS_TEST_TMPDIR/listed"
  repo="$BATS_TEST_DIRNAME/../.."
  mkdir -p "$HOME/.config/gcp" "$HOME/bin" "$HOME/dotfiles/gcp"
  cp -- "$repo"/gcp/{mise.toml,target.sh,targets.sh,target-value.sh} "$HOME/dotfiles/gcp/"
  cp -- "$repo/home/.local/bin/gcp" "$HOME/bin/"
  cat >"$HOME/bin/fzf" <<'SH'
#!/usr/bin/env bash
cat >"$LISTED"
[[ -n ${CHOICE-} ]] || exit 130
echo "$CHOICE"
SH
  chmod +x "$HOME/bin/fzf"
}

in_profile() {
  # shellcheck disable=SC2016
  /bin/bash -c '. "$0" >/dev/null; PATH="$HOME/bin:$PATH"; gcp "$@"; status=$?
    echo "after: ${GCP_TARGET-unset}"; exit "$status"' "$repo/home/.config/shell/profile" "$@"
}

add_targets() {
  local name
  for name; do
    echo "MYSQL_PWD=secret" >"$HOME/.config/gcp/$name.env"
  done
}

@test "gcp use lists the target names and exports the chosen one" {
  add_targets foo-dev foo-prod
  CHOICE=foo-prod run -0 --separate-stderr in_profile use
  diff -u <(printf '%s\n' foo-dev foo-prod) "$LISTED"
  diff -u <(printf '%s\n' GCP_TARGET=foo-prod 'after: foo-prod') <(echo "$output")
}

@test "gcp use keeps the current target when the choice is cancelled" {
  add_targets foo-dev foo-prod
  run -130 --separate-stderr in_profile use
  [[ $output == 'after: old-dev' ]]
}

@test "gcp use says how to add a target when there is none" {
  run -1 --separate-stderr in_profile use
  [[ $output == 'after: old-dev' ]]
  [[ $stderr == *"gcp target add"* ]]
  [[ ! -e $LISTED ]]
}

@test "gcp use NAME exports that target without asking" {
  add_targets foo-dev foo-prod
  run -0 --separate-stderr in_profile use foo-prod
  diff -u <(printf '%s\n' GCP_TARGET=foo-prod 'after: foo-prod') <(echo "$output")
  [[ -z $stderr ]]
  [[ ! -e $LISTED ]]
}

@test "gcp use NAME keeps the current target and lists the targets when NAME is not one" {
  add_targets foo-dev foo-prod
  for name in foo prod; do
    run -1 --separate-stderr in_profile use "$name"
    [[ $output == 'after: old-dev' ]] || return
    [[ $stderr == *"No target named '$name'. Targets: foo-dev foo-prod"* ]] || return
  done
}

@test "gcp use rejects a name that no target can have" {
  add_targets foo-dev foo-prod
  for name in ../gcp/foo-dev 'foo-*' - '' $'foo-dev\nfoo-prod'; do
    run -2 --separate-stderr in_profile use "$name"
    [[ $output == 'after: old-dev' ]] || return
    [[ $stderr == *"A target needs a name"* ]] || return
  done
  [[ ! -e $LISTED ]]
}

@test "gcp use --unset clears the target, even when there is none to choose" {
  run -0 --separate-stderr in_profile use --unset
  diff -u <(printf '%s\n' 'GCP_TARGET is unset' 'after: unset') <(echo "$output")
}

@test "gcp use rejects --unset with a name and keeps the current target" {
  add_targets foo-dev
  run -2 --separate-stderr in_profile use foo-dev --unset
  [[ $output == 'after: old-dev' ]]
  [[ $stderr == *"not both"* ]]
}

@test "gcp use --help shows the help and keeps the current target" {
  add_targets foo-dev
  for args in --help -h 'foo-dev --help'; do
    # shellcheck disable=SC2086
    run -0 --separate-stderr in_profile use $args
    [[ $output == *'Usage: use'* ]] || return
    [[ $output != *GCP_TARGET=* ]] || return
    [[ ${lines[-1]} == 'after: old-dev' ]] || return
  done
}

@test "without the shell function, gcp use prints only the name" {
  add_targets foo-dev
  run -0 --separate-stderr "$HOME/bin/gcp" use foo-dev
  [[ $output == foo-dev ]]
  [[ -z $stderr ]]
  run -0 --separate-stderr "$HOME/bin/gcp" use --unset
  [[ -z $output$stderr ]]
}

@test "gcp runs every other task with its arguments, input and exit status" {
  printf '#!/bin/sh\nprintf "%%s\\n" "$@"\ncat\nexit 7\n' >"$HOME/dotfiles/gcp/run.sh"
  chmod +x "$HOME/dotfiles/gcp/run.sh"
  run -7 --separate-stderr in_profile build-trigger 'my trigger' <<<typed
  diff -u - <(echo "$output") <<'EOF'
bash
scripts/cloudbuild/trigger.sh
my trigger
typed
after: old-dev
EOF
}
