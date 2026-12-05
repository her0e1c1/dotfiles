#!/usr/bin/env bash

# Drive this checkout in disposable environments. See ../SKILL.md.

set -euo pipefail

repo=$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")/../../../.." && pwd -P)
base=${DOTFILES_VERIFY_DIR:-$HOME/.cache/dotfiles-verify}
image=dotfiles-verify:wsl

die() {
  echo "verify: $1" >&2
  exit 1
}

usage() {
  cat <<'USAGE'
Usage: verify.sh <command>
  launch [--fresh]          start a container with this checkout and run the wsl installer
  doctor RUN                read-only health check
  exec RUN 'COMMAND'        run a bash command as the test user in ~/dotfiles
  term RUN                  start a terminal running tmux with the installed config
  type RUN 'TEXT'           type a line into the terminal and press Enter
  keys RUN KEY...           send tmux key names, such as M-u h
  wait RUN 'REGEX' [SECS]   wait until the screen matches
  shot RUN LABEL            save and print the screen
  macos-dot RUN             run the dotfiles and vscode steps into a scratch HOME (macOS)
  nvim RUN ARGS...          run nvim_start with a run-scoped image and volumes
  cleanup RUN               remove what the run created, keeping its evidence
USAGE
}

load_run() {
  run=${1:?RUN is required}
  run_dir=$base/runs/$run
  evidence=$base/evidence/$run
  container=dotfiles-verify-$run
  [[ -d $run_dir ]] || die "unknown run: $run"
}

# Tracked and untracked files, so uncommitted edits are verified and ignored files such as .env stay out.
source_files() {
  git -C "$repo" ls-files -z --cached --others --exclude-standard |
    while IFS= read -r -d '' file; do
      if [[ -e $repo/$file || -L $repo/$file ]]; then
        printf '%s\0' "$file"
      fi
    done
}

fingerprint() {
  source_files | while IFS= read -r -d '' file; do
    printf '%s\n' "$file"
    if [[ -L $repo/$file ]]; then
      readlink "$repo/$file"
    else
      cat "$repo/$file"
    fi
  done | shasum | cut -d' ' -f1
}

pack_source() {
  source_files | COPYFILE_DISABLE=1 tar --no-xattrs -C "$repo" --null -T - -cf -
}

in_container() {
  docker exec -u tester -w /home/tester -e HOME=/home/tester -e USER=tester \
    -e LANG=C.UTF-8 -e TERM=xterm-256color "$container" "$@"
}

# The outer tmux is only a terminal emulator. The inner one loads the installed ~/.tmux.conf,
# and keys sent to the outer pane reach the inner client as real keystrokes.
outer() {
  in_container tmux -L outer -f /dev/null "$@"
}

build_image() {
  local packages
  packages=$(awk '
    /^\[/ { s = ($0 == "[apt]"); a = 0; next }
    s && /^packages = \[/ { a = 1; next }
    a && /^\]/ { a = 0 }
    a && !/^[[:space:]]*#/ { gsub(/[",[:space:]]/, ""); print }
  ' "$repo/scripts/targets.toml" | tr '\n' ' ')
  [[ -n $packages ]] || die "no apt packages found in scripts/targets.toml"
  # Preinstalling the apt packages keeps each launch short. Ubuntu on WSL ships python3, which
  # update_files in .profile requires, and vim, which runs .vimrc and backs the vi that .profile
  # falls back to. The container image ships neither.
  # The test user starts with /bin/sh so the shell step has a change to make.
  docker build -t "$image" - <<DOCKERFILE
FROM ubuntu:24.04
RUN apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y sudo python3 extrepo && extrepo enable mise && apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y $packages
RUN apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y vim
RUN useradd -m -s /bin/sh tester && echo 'tester ALL=(ALL) NOPASSWD:ALL' >/etc/sudoers.d/tester
ENV PATH=/home/tester/.local/share/mise/shims:\$PATH
DOCKERFILE
}

cmd_launch() {
  local fresh=${1:-}
  [[ -z $fresh || $fresh == --fresh ]] || die "unknown launch option: $fresh"
  docker info >/dev/null 2>&1 || die "Docker is not running"
  run=$(date +%Y%m%d-%H%M%S)-$$
  run_dir=$base/runs/$run
  evidence=$base/evidence/$run
  container=dotfiles-verify-$run
  mkdir -p "$run_dir" "$evidence"
  echo "RUN=$run"
  echo "EVIDENCE=$evidence"
  build_image >"$evidence/image-build.log" 2>&1 || die "image build failed, see $evidence/image-build.log"
  docker run -d --name "$container" --label dotfiles-verify="$run" "$image" sleep infinity >/dev/null
  fingerprint >"$run_dir/fingerprint"
  {
    echo "commit: $(git -C "$repo" rev-parse HEAD)"
    echo "fingerprint: $(cat "$run_dir/fingerprint")"
    git -C "$repo" status --short
  } >"$evidence/source.txt"
  pack_source | docker exec -i -u tester "$container" bash -c 'mkdir ~/dotfiles && tar -C ~/dotfiles -xf -'
  if [[ $fresh != --fresh ]]; then
    cmd_exec "$run" './scripts/bootstrap.sh wsl' || die "installer failed, see $evidence/commands.log. Run cleanup $run"
  fi
  echo "ready: $run"
}

cmd_doctor() {
  load_run "$1"
  local owner state failed=0
  owner=$(docker inspect -f '{{index .Config.Labels "dotfiles-verify"}}' "$container" 2>/dev/null) || die "container $container is missing"
  [[ $owner == "$run" ]] || die "container $container belongs to another run"
  state=$(docker inspect -f '{{.State.Running}}' "$container")
  [[ $state == true ]] || die "container $container is not running"
  echo "ok: container $container is running"
  if [[ $(fingerprint) == "$(cat "$run_dir/fingerprint")" ]]; then
    echo "ok: container matches the checkout"
  else
    echo "FAIL: the checkout changed since launch. Clean up and launch again"
    failed=1
  fi
  # The test user's HOME must expand inside the container.
  # shellcheck disable=SC2016
  if in_container bash -c '[[ $(readlink ~/.tmux.conf) == "$HOME/dotfiles/home/.tmux.conf" ]]'; then
    echo "ok: dotfiles are linked"
  else
    echo "FAIL: ~/.tmux.conf is not linked. Expected only after launch --fresh"
    failed=1
  fi
  return "$failed"
}

cmd_exec() {
  load_run "$1"
  local status=0
  # tee keeps the transcript even when the command fails.
  {
    printf '$ %s\n' "$2"
    in_container bash -c "cd ~/dotfiles 2>/dev/null; $2" 2>&1 || status=$?
    printf '[exit %s]\n' "$status"
    echo "$status" >"$run_dir/status"
  } | tee -a "$evidence/commands.log"
  return "$(cat "$run_dir/status")"
}

cmd_term() {
  load_run "$1"
  outer new-session -d -s outer -x 160 -y 40 'env -u TMUX tmux new-session -s main'
  cmd_wait "$run" '\[.*:main\]' 20
  cmd_wait "$run" '\]\$' 20
}

log_input() {
  printf '> %s\n' "$*" >>"$evidence/commands.log"
}

cmd_type() {
  load_run "$1"
  log_input "type $2"
  outer send-keys -t outer -l -- "$2"
  outer send-keys -t outer Enter
}

cmd_keys() {
  load_run "$1"
  shift
  log_input "keys $*"
  local key
  # Send one key at a time, with a pause, so tmux does not read a prefix and its key as a paste.
  for key in "$@"; do
    outer send-keys -t outer -- "$key"
    sleep 0.3
  done
}

cmd_wait() {
  load_run "$1"
  local pattern=$2 seconds=${3:-15} i screen=''
  for ((i = 0; i < seconds * 5; i++)); do
    screen=$(outer capture-pane -p -t outer)
    # Save the matching screen, because a message can vanish before the next shot.
    if grep -Eq -- "$pattern" <<<"$screen"; then
      printf '> wait matched %s\n%s\n' "$pattern" "$screen" >>"$evidence/waits.log"
      return 0
    fi
    sleep 0.2
  done
  printf '%s\n' "$screen" >&2
  die "screen never matched: $pattern"
}

cmd_shot() {
  load_run "$1"
  local label=${2:?LABEL is required}
  log_input "shot $label"
  sleep 0.5
  outer capture-pane -p -t outer | tee "$evidence/screen-$label.txt"
}

cmd_macos_dot() {
  load_run "$1"
  [[ $(uname -s) == Darwin ]] || die "macos-dot needs macOS"
  local home=$run_dir/macos-home
  mkdir -p "$home/dotfiles" "$home/Library/Application Support/Code/User"
  pack_source | tar -C "$home/dotfiles" -xf -
  # Only these two steps stay inside HOME. The other macOS steps change the real machine.
  {
    env -i HOME="$home" PATH=/usr/bin:/bin /bin/bash "$home/dotfiles/scripts/sync.sh" macos --step dotfiles --step vscode
    echo "--- links"
    find "$home" -path "$home/dotfiles" -prune -o -type l -print | while IFS= read -r link; do
      printf '%s -> %s\n' "${link#"$home"/}" "$(readlink "$link")"
    done
  } 2>&1 | tee "$evidence/macos-dot.log"
}

cmd_nvim() {
  load_run "$1"
  shift
  local tag=dotfiles-verify-nvim:$run home=$run_dir/nvim-home
  mkdir -p "$home"
  ln -sfn "$repo" "$home/dotfiles"
  if ! docker image inspect "$tag" >/dev/null 2>&1; then
    {
      docker build -t "$tag" "$repo/neovim"
      # The image bakes in a copy of neovim/lua. Remove it, as CI does, so only the mounts supply it.
      docker run --name "$container-strip" "$tag" sh -c 'cd ~/.config/nvim/lua && rm -rf custom plugins config/options.lua'
      docker commit "$container-strip" "$tag"
      docker rm "$container-strip"
    } >"$evidence/nvim-build.log" 2>&1 || die "Neovim image build failed, see $evidence/nvim-build.log"
  fi
  # nvim_start hardcodes the user's image and volume names, so rename them at the docker boundary.
  # shellcheck disable=SC2016
  env HOME="$home" DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}" VERIFY_TAG="$tag" VERIFY_PREFIX="$container" \
    bash --noprofile --norc -c '
      cd "$1"
      shift
      source home/.profile >/dev/null
      docker() {
        local args=() arg
        for arg in "$@"; do
          case $arg in
          nvim:stable) arg=$VERIFY_TAG ;;
          nvim-cache | nvim-cache:* | nvim-state | nvim-state:* | nvim-data-*) arg=$VERIFY_PREFIX-$arg ;;
          name=^nvim-data-) arg=name=^$VERIFY_PREFIX-nvim-data- ;;
          esac
          args+=("$arg")
        done
        # Rename listed volumes back, so nvim_start keeps the data volume of the current image.
        if [[ $1 == volume && $2 == ls ]]; then
          command docker "${args[@]}" | sed "s/^$VERIFY_PREFIX-//"
        else
          command docker "${args[@]}"
        fi
      }
      nvim_start "$@"
    ' verify "$repo" "$@" </dev/null 2>&1 | tee -a "$evidence/nvim.log"
}

cmd_cleanup() {
  load_run "$1"
  docker rm -f "$container" "$container-strip" >/dev/null 2>&1 || true
  # shellcheck disable=SC2046 # Volume names have no spaces.
  docker volume rm "$container-nvim-cache" "$container-nvim-state" \
    $(docker volume ls --quiet --filter "name=^$container-nvim-data-") >/dev/null 2>&1 || true
  docker image rm "dotfiles-verify-nvim:$run" >/dev/null 2>&1 || true
  rm -rf "$run_dir"
  echo "cleaned: $run"
  echo "evidence kept: $evidence"
}

command=${1:-}
[[ $# -gt 0 ]] && shift
case $command in
launch) cmd_launch "$@" ;;
doctor) cmd_doctor "$@" ;;
exec) cmd_exec "$@" ;;
term) cmd_term "$@" ;;
type) cmd_type "$@" ;;
keys) cmd_keys "$@" ;;
wait) cmd_wait "$@" ;;
shot) cmd_shot "$@" ;;
macos-dot) cmd_macos_dot "$@" ;;
nvim) cmd_nvim "$@" ;;
cleanup) cmd_cleanup "$@" ;;
*)
  usage
  exit 2
  ;;
esac
