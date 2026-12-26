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
  launch                    start a container with this checkout and run the wsl installer
  launch --fresh            start a container with this checkout for a manual install
  doctor RUN                read-only health check
  exec RUN 'COMMAND'        run a bash command as the test user in ~/dotfiles
  term RUN                  start a terminal running tmux with the installed config
  nvim-term RUN             start a host terminal for the nvim launcher, driven instead until term
  type RUN 'TEXT'           type a line into the terminal and press Enter
  keys RUN KEY...           send tmux key names, such as M-u h
  wait RUN 'REGEX' [SECS]   wait until the screen matches
  shot RUN LABEL            save and print the screen
  resize RUN COLS ROWS      resize the terminal
  macos-dot RUN             run the dotfiles and vscode steps into a scratch HOME (macOS)
  nvim RUN ARGS...          run the nvim launcher with a run-scoped image and volumes
  gcp RUN 'COMMAND'         run a bash command on the host with the gcloud, bq, kubectl and k9s launchers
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
# and keys sent to the outer pane reach the inner client as real keystrokes. After nvim-term, the
# emulator is a tmux on the host, because the nvim launcher needs the host's Docker. Its socket
# stays in the run's state directory, because tmux leaves the file behind when the server exits.
outer() {
  if [[ -e $run_dir/nvim-term ]]; then
    tmux -S "$run_dir/tmux.sock" -f /dev/null "$@"
  else
    in_container tmux -L outer -f /dev/null "$@"
  fi
}

build_image() {
  local packages repositories
  packages=$(
    SCRIPTS_DIR="$repo/scripts"
    # shellcheck source=scripts/lib/common.sh
    source "$SCRIPTS_DIR/lib/common.sh"
    { config_packages apt && config_array apt optional; } | tr '\n' ' '
  ) || return 1
  repositories=$(
    SCRIPTS_DIR="$repo/scripts"
    # shellcheck source=scripts/lib/common.sh
    source "$SCRIPTS_DIR/lib/common.sh"
    config_array apt extrepo | tr '\n' ' '
  ) || return 1
  # Preinstalling the apt packages, optional ones included, keeps each launch short. Ubuntu has every
  # optional package, so the apt step would otherwise download them on each launch. Ubuntu on WSL
  # ships python3, which abspath, urlencode and other shell profile helpers require, vim, which
  # runs .vimrc and backs the vi that the nvim launcher falls back to, and lsof, which my port kill
  # requires. The container image ships none.
  # The test user starts with /bin/sh so the shell step has a change to make.
  docker build -t "$image" - <<DOCKERFILE
FROM ubuntu:24.04
RUN apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y sudo python3 extrepo && for repository in $repositories; do extrepo enable \$repository || exit 1; done && apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y $packages
RUN apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y vim lsof
RUN useradd -m -s /bin/sh tester && echo 'tester ALL=(ALL) NOPASSWD:ALL' >/etc/sudoers.d/tester
ENV PATH=/home/tester/.local/share/mise/shims:\$PATH
DOCKERFILE
}

cmd_launch() {
  local fresh=${1:-}
  [[ -z $fresh || $fresh == --fresh ]] || die "unknown launch option: $fresh"
  docker info >/dev/null 2>&1 || die "Docker is not running"
  run=$(date +%Y%m%d-%H%M%S)-$$
  mkdir -p "$base/runs/$run" "$base/evidence/$run"
  load_run "$run"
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
  # bootstrap.sh clones unless ~/dotfiles has a .git, so commit the copy. doctor.sh compares its
  # branch with origin/HEAD, which a clone has.
  pack_source | docker exec -i -u tester "$container" bash -c 'mkdir ~/dotfiles && cd ~/dotfiles && tar -xf - &&
    git init -q -b master && git add -A &&
    git -c user.name=Verifier -c user.email=verifier@example.invalid commit -qm "verify-dotfiles copy" &&
    git update-ref refs/remotes/origin/master HEAD &&
    git symbolic-ref refs/remotes/origin/HEAD refs/remotes/origin/master'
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
  rm -f "$run_dir/nvim-term"
  # -A attaches to main when it is left over, such as after a key killed the session it showed.
  outer new-session -d -s outer -x 160 -y 40 'env -u TMUX tmux new-session -A -s main'
  cmd_wait "$run" '\[.*:main\]' 20
  cmd_wait "$run" '\]\$' 20
}

cmd_nvim_term() {
  load_run "$1"
  nvim_prepare
  touch "$run_dir/nvim-term"
  # A plain Bash, because the installed shell profile would put the real docker ahead of the shim.
  # BASH_SILENCE_DEPRECATION_WARNING keeps Apple's /bin/bash from printing its zsh notice on screen.
  outer new-session -d -s outer -x 160 -y 40 -c "$repo" \
    env "${nvim_env[@]}" PS1='nvim-term$ ' BASH_SILENCE_DEPRECATION_WARNING=1 bash --norc --noprofile
  cmd_wait "$run" '^nvim-term\$' 20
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

cmd_resize() {
  load_run "$1"
  local cols=${2:?COLS is required} rows=${3:?ROWS is required}
  log_input "resize $cols $rows"
  outer resize-window -t outer -x "$cols" -y "$rows"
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

# Build the run's Neovim image, write the docker shim, and set nvim_env to the environment that
# runs the launcher against them.
nvim_prepare() {
  local tag=dotfiles-verify-nvim:$run home=$run_dir/nvim-home
  mkdir -p "$home/bin"
  ln -sfn "$repo" "$home/dotfiles"
  ln -sfn "$repo/home/.local/bin/nvim" "$home/bin/nvim"
  if ! docker image inspect "$tag" >/dev/null 2>&1; then
    docker build -t "$tag" "$repo/neovim" >"$evidence/nvim-build.log" 2>&1 ||
      die "Neovim image build failed, see $evidence/nvim-build.log"
  fi
  # The launcher uses exec docker, which looks for an executable on PATH.
  cat >"$home/bin/docker" <<'DOCKER'
#!/usr/bin/env bash
set -euo pipefail

args=()
for arg in "$@"; do
  case $arg in
    nvim:stable) arg=$VERIFY_TAG ;;
    nvim-cache:* | nvim-state:*) arg=$VERIFY_PREFIX-$arg ;;
  esac
  args+=("$arg")
done
exec "$VERIFY_DOCKER" "${args[@]}"
DOCKER
  chmod +x "$home/bin/docker"

  nvim_env=(
    HOME="$home" DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}"
    PATH="$home/bin:$PATH" VERIFY_DOCKER="$(type -P docker)"
    VERIFY_TAG="$tag" VERIFY_PREFIX="$container"
  )
}

cmd_nvim() {
  load_run "$1"
  shift
  nvim_prepare
  cd "$repo"
  env "${nvim_env[@]}" nvim "$@" </dev/null 2>&1 | tee -a "$evidence/nvim.log"
}

# Run the Google Cloud launchers against a run-scoped Compose project, so that the user's sign-in and
# kubeconfig volumes stay untouched. The command starts in a scratch directory that keeps its files
# between calls.
cmd_gcp() {
  load_run "$1"
  local home=$run_dir/gcp-home status=0
  mkdir -p "$home/bin" "$home/work"
  ln -sfn "$repo" "$home/dotfiles"
  # compose.yaml gives both volumes fixed names, which the project name does not change.
  printf 'volumes:\n  gcloud_credentials:\n    name: %s\n  kube_credentials:\n    name: %s\n' \
    "$container-gcloud" "$container-kube" >"$home/compose.yaml"
  # The launcher uses exec docker, which looks for an executable on PATH.
  cat >"$home/bin/docker" <<'DOCKER'
#!/usr/bin/env bash
set -euo pipefail

args=()
for arg in "$@"; do
  args+=("$arg")
  case $arg in
    */dotfiles/gcp/compose.yaml) args+=(-f "$HOME/compose.yaml" -p "$VERIFY_PREFIX") ;;
  esac
done
exec "$VERIFY_DOCKER" "${args[@]}"
DOCKER
  chmod +x "$home/bin/docker"
  {
    printf '$ %s\n' "$2"
    (
      cd "$home/work"
      env HOME="$home" DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}" VERIFY_DOCKER="$(type -P docker)" \
        VERIFY_PREFIX="$container" PATH="$repo/home/.local/bin:$home/bin:$PATH" bash -c "$2" </dev/null
    ) 2>&1 || status=$?
    printf '[exit %s]\n' "$status"
    echo "$status" >"$run_dir/status"
  } | tee -a "$evidence/gcp.log"
  return "$(cat "$run_dir/status")"
}

cmd_cleanup() {
  load_run "$1"
  tmux -S "$run_dir/tmux.sock" kill-server >/dev/null 2>&1 || true
  # A Neovim container that Ctrl-q q detached from the host terminal keeps running and holds the volumes.
  docker ps -aq --filter "volume=$container-nvim-cache" | xargs docker rm -f >/dev/null 2>&1 || true
  docker rm -f "$container" "$container-strip" >/dev/null 2>&1 || true
  docker ps -aq --filter "label=com.docker.compose.project=$container" | xargs docker rm -f >/dev/null 2>&1 || true
  docker network rm "${container}_default" >/dev/null 2>&1 || true
  docker volume rm "$container-nvim-cache" "$container-nvim-state" "$container-gcloud" "$container-kube" \
    >/dev/null 2>&1 || true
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
nvim-term) cmd_nvim_term "$@" ;;
type) cmd_type "$@" ;;
keys) cmd_keys "$@" ;;
wait) cmd_wait "$@" ;;
shot) cmd_shot "$@" ;;
resize) cmd_resize "$@" ;;
macos-dot) cmd_macos_dot "$@" ;;
nvim) cmd_nvim "$@" ;;
gcp) cmd_gcp "$@" ;;
cleanup) cmd_cleanup "$@" ;;
*)
  usage
  exit 2
  ;;
esac
