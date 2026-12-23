#!/usr/bin/env bats

# Test gcloud_dev with a stub launcher, so no test starts a container.

# For run -<status>.
bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" CALLS="$BATS_TEST_TMPDIR/calls"
  mkdir -p "$HOME/dotfiles/gcp" "$HOME/my work"
  # Records the directory and one argument per line, then exits like a shell that ended with 3.
  cat >"$HOME/dotfiles/gcp/run.sh" <<'SH'
#!/usr/bin/env bash
printf '%s\n' "$PWD" "$@" >"$CALLS"
exit 3
SH
  chmod +x "$HOME/dotfiles/gcp/run.sh"
  cd "$HOME/my work" || return
}

# /bin/bash is Bash 3.2 on macOS.
dev() {
  # shellcheck disable=SC2016
  /bin/bash -c '. "$0" >/dev/null; gcloud_dev "$@"' "$BATS_TEST_DIRNAME/../home/.config/shell/profile" "$@"
}

@test "gcloud_dev opens Bash in the current directory and returns its status" {
  run -3 dev
  diff -u <(printf '%s\n' "$PWD" bash) "$CALLS"
}

@test "gcloud_dev passes its arguments to Bash" {
  run -3 dev -c "echo a b"
  diff -u <(printf '%s\n' "$PWD" bash -c "echo a b") "$CALLS"
}
