#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  export PATH="$HOME/bin:$BATS_TEST_DIRNAME/../../my/bin:$PATH"
  export HISTFILE="$HOME/.bash_history"
  mkdir -p "$HOME/bin"
  cd -- "$HOME" || return
  cat >bin/fzf <<'SH'
#!/bin/bash
[[ ! -e /dev/fd/5 && ! -e /dev/fd/6 ]] || exit 9
printf '%s\n' "$@" >>args
tee records | tr '\0' '\n' >>rows
echo >>rows
IFS= read -r choice <selections || exit 130
sed '1d' selections >rest && mv rest selections
printf '\0%s\0' "$choice"
SH
  chmod +x bin/fzf
}

@test "my s new follows lazy Bash completions across choices without changing the caller's completions" {
  printf '%s\n' build-trigger 'test project' >selections
  run -130 --separate-stderr bash -s <<'SH'
eval "$(my init bash)"
_load() { complete -F _cloud cloud; return 124; }
_cloud() {
  [[ $COMP_KEY == 9 && $COMP_POINT == "${#COMP_LINE}" && $1 == cloud && -z $2 ]] || return 1
  case $COMP_CWORD:$3 in
  1:cloud) COMPREPLY=('build-trigger ') ;;
  2:build-trigger) COMPREPLY=('test project') ;;
  '3:test project') COMPREPLY=(--substitutions) ;;
  esac
}
complete -D -F _load
my s new cloud || status=$?
complete -p cloud 2>/dev/null && exit 8
exit "$status"
SH
  [[ -z $output && -z $stderr ]]
  grep -Fx -- '--substitutions' rows
  grep -Fx "cloud build-trigger 'test project'" args
}

@test "my s new gcp offers trigger names and then run options without starting a build" {
  export GCP_TARGET=dev
  unset CLOUDSDK_CORE_PROJECT KUBECONFIG
  PATH="$BATS_TEST_DIRNAME/../../home/.local/bin:$PATH"
  mkdir -p dotfiles .config/gcp
  ln -s "$BATS_TEST_DIRNAME/../../gcp" dotfiles/gcp
  printf '%s\n' GOOGLE_CLOUD_PROJECT=demo-project DEFAULT_LOCATION=global >.config/gcp/dev.env
  cat >bin/docker <<'SH'
#!/bin/bash
echo "$*" >>"$HOME/calls"
[[ $* == *'gcloud builds triggers list '* ]] || exit 1
echo '[{"name":"deploy-api"},{"name":"deploy-web"}]'
SH
  chmod +x bin/docker
  touch local-file
  printf '%s\n' trigger run deploy-web >selections
  run -130 bash -s "$BATS_TEST_DIRNAME/../../home/.config/shell/completion.sh" <<'SH'
source "$1" 2>/dev/null
eval "$(my init bash)"
my s new gcp
SH
  [[ $(wc -l <calls) -eq 1 ]]
  grep -F 'gcloud builds triggers list ' calls
  grep -Fx deploy-api rows
  grep -Fx 'gcp trigger run deploy-web' args
  tr '\0' '\n' <records | grep -Fx -- '--substitutions'
  run ! grep -F local-file rows
}

@test "my snippet edits live history and offers a registered word list without running the command" {
  echo 'History   demo' >selections
  echo 'old command' >"$HISTFILE"
  run -130 bash -s <<'SH'
eval "$(my init bash)"
history -c
history -s demo
demo() { touch ran; }
complete -W 'show deploy' demo
my snippet
SH
  grep -Fx 'History   demo' rows
  grep -Fx show rows
  grep -Fx deploy rows
  run ! grep -F 'old command' rows
  [[ ! -e ran ]]
}

@test "my s keeps a live heredoc in one history entry" {
  : >selections
  printf '%s\n' '#1700000000' '  42  items' >"$HISTFILE"
  run -130 bash -s <<'SH'
eval "$(my init bash)"
history -c
history -r "$HISTFILE"
history -s 'echo done'
history -s $'cat <<END >/dev/null\n   42  echo sample\n    2  ??literal\n\nEND'
history -s 'echo done'
my s
SH
  printf '%s\0%s\0%s\0%s' '+ New command' 'History   echo done' \
    $'History   cat <<END >/dev/null\n   42  echo sample\n    2  ??literal\n\nEND' 'History     42  items' >expected
  cmp expected records
}

@test "a new snippet can start with a command known only to the interactive shell" {
  : >selections
  run -130 bash -s <<'SH'
eval "$(my init bash)"
my_shell_command() { touch ran; }
my s new
SH
  grep -Fx my_shell_command rows
  [[ ! -e ran ]]
}

@test "clearing live history hides commands still on disk" {
  : >selections
  echo 'old command' >"$HISTFILE"
  run -130 bash -s <<'SH'
eval "$(my init bash)"
history -c
my s
SH
  printf '%s' '+ New command' >expected
  cmp expected records
}
