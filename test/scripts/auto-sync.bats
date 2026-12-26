#!/usr/bin/env bats

# Run the real hourly job, sync, and doctor scripts for the auto-sync step in a temporary home. A stub
# stands in for launchctl, so no test touches the agents of this machine. It keeps the definition that
# launchd has loaded in $loaded, and kills the running job on bootout, as launchd does.

setup() {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$BATS_TEST_TMPDIR/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  # The scripts read the OS from OSTYPE. The step exists only on macOS, and CI runs on Linux.
  export OSTYPE=darwin

  dotfiles="$HOME/dotfiles"
  mkdir -p "$dotfiles/home" "$HOME/Library/Logs"
  cp -R -- "$BATS_TEST_DIRNAME/../../scripts" "$dotfiles/scripts"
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
  [[ -z ${3:-} || -e $3 ]] && [[ -e $loaded && ! -e $loaded.stuck ]] && rm "$loaded" || exit
  [[ ! -e $loaded.pgid ]] || kill -KILL -- "-$(cat "$loaded.pgid")"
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

# auto-sync.sh puts the Homebrew directories first on PATH, so only a function can replace mise there.
# launchd sets XPC_SERVICE_NAME to the label for the job itself, and its child processes read 0.
mise() {
  case $* in
  "run clean") XPC_SERVICE_NAME=0 /bin/bash "$HOME/dotfiles/scripts/doctor.sh" --fix ;;
  "run sync")
    [[ ! -e $loaded.offline ]] || { echo "could not pull" && return 1; }
    XPC_SERVICE_NAME=0 /bin/bash "$HOME/dotfiles/scripts/sync.sh"
    ;;
  *) return 64 ;;
  esac
}

# Run auto-sync.sh in a process group of its own, as launchd does.
hourly_job() (
  export -f mise
  set -m
  # shellcheck disable=SC2016 # The job expands these.
  XPC_SERVICE_NAME=$label /bin/bash -c 'echo $$ >"$loaded.pgid"; exec /bin/bash "$0"' \
    "$dotfiles/scripts/auto-sync.sh" 3>&- &
  local status=0
  wait $! || status=$?
  rm "$loaded.pgid"
  cat "$HOME/Library/Logs/dotfiles-auto-sync.log"
  return "$status"
)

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

@test "the hourly job writes a changed definition and the next sync loads it" {
  install_agent
  cp "$plist" "$BATS_TEST_TMPDIR/new"
  echo old | tee "$plist" >"$loaded"

  # The definition stays pending in the second run, which must not fail because of it.
  local _
  for _ in 1 2; do
    hourly_job
    cmp "$BATS_TEST_TMPDIR/new" "$plist"
    [[ $(cat "$loaded") == old ]]
  done
  run doctor
  [[ $status -ne 0 ]]

  sync_step
  cmp "$BATS_TEST_TMPDIR/new" "$loaded"
  doctor
}

@test "the hourly job removes its own agent when auto-sync is off" {
  install_agent
  auto_sync off
  run hourly_job
  [[ ! -e $plist && ! -e $loaded ]]
}

@test "doctor reports a failed hourly job until the job succeeds" {
  local failed="$HOME/Library/Logs/dotfiles-auto-sync.failed.log"
  install_agent
  touch "$loaded.offline"
  run hourly_job
  [[ $status -ne 0 ]]
  grep -qxF "could not pull" "$failed"
  run doctor
  [[ $status -ne 0 && $output == *"$failed"* ]]
  # The hourly job runs doctor.sh --fix, so an old failure there would make every later run fail.
  /bin/bash "$dotfiles/scripts/doctor.sh" --fix

  rm "$loaded.offline"
  hourly_job
  [[ ! -e $failed ]]
  doctor
}
