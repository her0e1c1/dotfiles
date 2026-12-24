#!/usr/bin/env bats

# Test gcp_use with a stub fzf, so no test waits for a choice.

# For run --separate-stderr and run -<status>.
bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" LISTED="$BATS_TEST_TMPDIR/listed"
  export GCP_TARGET=old-dev
  mkdir -p "$HOME/.config/gcp" "$HOME/bin"
  # Records the list, then chooses $CHOICE, or cancels like Esc without one.
  cat >"$HOME/bin/fzf" <<'SH2'
#!/usr/bin/env bash
cat >"$LISTED"
[[ -n ${CHOICE-} ]] || exit 130
echo "$CHOICE"
SH2
  chmod +x "$HOME/bin/fzf"
}

# Runs gcp_use with the arguments, then prints what a command started later in the same shell sees.
# /bin/bash is Bash 3.2 on macOS.
use() {
  # shellcheck disable=SC2016
  /bin/bash -c '. "$0" >/dev/null; PATH="$HOME/bin:$PATH"; gcp_use "$@"; status=$?
    printenv GCP_TARGET; exit "$status"' "$BATS_TEST_DIRNAME/../home/.config/shell/profile" "$@"
}

add_targets() {
  local name
  for name; do
    echo "MYSQL_PWD=secret" >"$HOME/.config/gcp/$name.env"
  done
}

@test "gcp_use lists the target names and exports the chosen one" {
  add_targets foo-dev foo-prod
  CHOICE=foo-prod run -0 use
  diff -u <(printf '%s\n' foo-dev foo-prod) "$LISTED"
  diff -u <(printf '%s\n' GCP_TARGET=foo-prod foo-prod) <(echo "$output")
}

@test "gcp_use keeps the current target when the choice is cancelled" {
  add_targets foo-dev
  run -130 use
  [[ "$output" == old-dev ]]
}

@test "gcp_use says how to add a target when there is none" {
  run -1 --separate-stderr use
  [[ "$output" == old-dev ]]
  [[ "$stderr" == *"mise run add-target"* ]]
  [[ ! -e "$LISTED" ]]
}

@test "gcp_use NAME exports that target without asking" {
  add_targets foo-dev foo-prod
  run -0 --separate-stderr use foo-prod
  diff -u <(printf '%s\n' GCP_TARGET=foo-prod foo-prod) <(echo "$output")
  [[ -z "$stderr" ]]
  [[ ! -e "$LISTED" ]]
}

@test "gcp_use NAME keeps the current target and lists the targets when NAME is not one" {
  add_targets foo-dev foo-prod
  for name in foo prod ../gcp/foo-dev 'foo-*' ''; do
    run -1 --separate-stderr use "$name"
    [[ "$output" == old-dev ]] || return
    [[ "$stderr" == *"foo-dev foo-prod"* ]] || return
  done
  [[ ! -e "$LISTED" ]]
}

@test "gcp_use - unsets the target, even when there is none to choose" {
  run -0 --separate-stderr use -
  [[ "$output" == "GCP_TARGET is unset" ]]
}
