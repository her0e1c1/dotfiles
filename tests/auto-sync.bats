#!/usr/bin/env bats

# Run the real sync and doctor scripts for the auto-sync step in a temporary home. A stub stands in
# for launchctl, so no test touches the agents of this machine. It keeps the definition that launchd
# has loaded in $loaded.

setup() {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$BATS_TEST_TMPDIR/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  # The scripts read the OS from OSTYPE. The step exists only on macOS, and CI runs on Linux.
  export OSTYPE=darwin

  dotfiles="$HOME/dotfiles"
  mkdir -p "$dotfiles/home" "$HOME/Library/Logs"
  cp -R -- "$BATS_TEST_DIRNAME/../scripts" "$dotfiles/scripts"
  # doctor.sh has no check for the macos step, so only auto-sync can report a problem.
  cat >"$dotfiles/scripts/targets.toml" <<<'[macos]
install = ["macos"]
sync = ["auto-sync"]
system = ["macos"]'
  echo .env >"$dotfiles/.gitignore"
  git init -q -b master "$dotfiles"
  git -C "$dotfiles" add .
  git -C "$dotfiles" commit -q -m first
  # Look like a clone on its default branch.
  git -C "$dotfiles" update-ref refs/remotes/origin/master HEAD
  git -C "$dotfiles" symbolic-ref refs/remotes/origin/HEAD refs/remotes/origin/master

  label=com.github.her0e1c1.dotfiles.auto-sync
  plist="$HOME/Library/LaunchAgents/$label.plist"
  export loaded="$BATS_TEST_TMPDIR/loaded"
  service="gui/$(id -u)/$label"
  export service
  mkdir "$BATS_TEST_TMPDIR/bin"
  export PATH="$BATS_TEST_TMPDIR/bin:$PATH"
  cat >"$BATS_TEST_TMPDIR/bin/launchctl" <<'STUB'
#!/bin/bash
case "$1 $2" in
"print $service") [[ -e $loaded ]] ;;
"bootout $service" | "bootout ${service%/*}")
  [[ -z ${3:-} || -e $3 ]] && [[ -e $loaded && ! -e $loaded.stuck ]] && rm "$loaded"
  ;;
"bootstrap ${service%/*}") [[ ! -e $loaded ]] && cp "$3" "$loaded" ;;
*)
  echo "unexpected: launchctl $*" >&2
  exit 64
  ;;
esac
STUB
  chmod +x "$BATS_TEST_TMPDIR/bin/launchctl"
}

# Usage: auto_sync on|off
auto_sync() {
  echo TARGET=macos >"$dotfiles/.env"
  [[ $1 == off ]] || echo AUTO_SYNC=1 >>"$dotfiles/.env"
}

sync_step() {
  /bin/bash "$dotfiles/scripts/sync.sh" --step auto-sync
}

doctor() {
  /bin/bash "$dotfiles/scripts/doctor.sh"
}

install_agent() {
  auto_sync on
  sync_step
  [[ -e $plist && -e $loaded ]]
  doctor
}

@test "turning auto-sync off removes the plist and the loaded job" {
  install_agent
  auto_sync off
  run doctor
  [[ $status -ne 0 ]]

  sync_step
  [[ ! -e $plist && ! -e $loaded ]]
  doctor
}

@test "turning auto-sync off stops a job whose plist is gone" {
  install_agent
  auto_sync off
  rm "$plist"
  run doctor
  [[ $status -ne 0 ]]

  sync_step
  [[ ! -e $loaded ]]
  doctor
}

@test "turning auto-sync off removes a plist that is not loaded" {
  install_agent
  auto_sync off
  rm "$loaded"
  run doctor
  [[ $status -ne 0 ]]

  sync_step
  [[ ! -e $plist ]]
  doctor
}

@test "auto-sync that is off and has no agent is not a problem" {
  auto_sync off
  sync_step
  doctor
}

@test "turning auto-sync off fails while the job stays loaded" {
  install_agent
  auto_sync off
  touch "$loaded.stuck"
  # The second run finds no plist, only the job.
  local _
  for _ in 1 2; do
    run sync_step
    [[ $status -ne 0 && $output != *removed* ]]
    run doctor
    [[ $status -ne 0 ]]
  done
}
