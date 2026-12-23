#!/usr/bin/env bats

# Test gcloud_projects with a stub fzf, so no test waits for a choice.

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

# Print what a command started later in the same shell sees. /bin/bash is Bash 3.2 on macOS.
projects() {
  # shellcheck disable=SC2016
  /bin/bash -c '. "$0" >/dev/null; PATH="$HOME/bin:$PATH"; gcloud_projects; status=$?
    printenv GCP_TARGET; exit "$status"' "$BATS_TEST_DIRNAME/../home/.config/shell/profile"
}

@test "gcloud_projects lists the target names and exports the chosen one" {
  echo "MYSQL_PWD=secret" | tee "$HOME/.config/gcp/foo-dev.env" >"$HOME/.config/gcp/foo-prod.env"
  CHOICE=foo-prod run -0 projects
  diff -u <(printf '%s\n' foo-dev foo-prod) "$LISTED"
  diff -u <(printf '%s\n' GCP_TARGET=foo-prod foo-prod) <(echo "$output")
}

@test "gcloud_projects keeps the current target when the choice is cancelled" {
  touch "$HOME/.config/gcp/foo-dev.env"
  run -130 projects
  [[ "$output" == old-dev ]]
}

@test "gcloud_projects says how to add a target when there is none" {
  run -1 --separate-stderr projects
  [[ "$output" == old-dev ]]
  [[ "$stderr" == *"mise run add-target"* ]]
  [[ ! -e "$LISTED" ]]
}
