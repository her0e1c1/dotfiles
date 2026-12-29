#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" HISTFILE="$BATS_TEST_TMPDIR/history"
  export HOMEBREW_PREFIX="$HOME/empty"
  mkdir -p "$HOME/.config/shell" "$HOME/.config/my" "$HOME/.local/bin" "$HOME/visited"
  ln -s "$BATS_TEST_DIRNAME/../../home/.config/shell/"{profile,completion.sh} "$HOME/.config/shell/"
  settings="$HOME/.config/my/my.toml"
  cd -- "$HOME" || return
  cat >"$HOME/.local/bin/stub" <<'SH'
#!/bin/bash
echo "${0##*/} $*" >>"$HOME/calls"
case ${0##*/} in
curl) printf 203.0.113.7 ;;
lsof) echo 123 ;;
fzf) { tr '\0' '\n' && echo; } >"$HOME/rows" && exit 130 ;;
esac
SH
  chmod +x "$HOME/.local/bin/stub"
  for cmd in curl lsof fzf kill mise; do
    ln -s stub "$HOME/.local/bin/$cmd"
  done
}

invoke_my() {
  # shellcheck disable=SC2016
  bash -c 'source "$HOME/.config/shell/profile"; my "$@"' bash "$@"
}

@test "my.toml changes the address lookup, the kill signal and the rows of my go" {
  printf '%s\n' 'ip_url = "https://ip.example"' 'ip_timeout = 2' 'port_kill_signal = "INT"' \
    'go_kinds = ["file", "dir"]' >"$settings"
  run -0 invoke_my ip global
  run -0 invoke_my port kill 3000
  grep -Fx 'curl -fsS --max-time 2 https://ip.example' calls
  grep -Fx 'kill -INT 123' calls
  run -0 invoke_my pt kill --force 3000
  grep -Fx 'kill -KILL 123' calls

  git init -q "$HOME/visited"
  echo "$HOME/visited" >.mydirs
  echo text >note
  echo "$HOME/note" >.recent_files
  run -130 invoke_my go
  diff -u <(printf '[file]\t%s\n[dir]\t%s\n' "$HOME/note" "$HOME/visited") rows
}

@test "a mistake in my.toml stops the commands that use it before they act, and my doctor reports it" {
  echo 'port_kill_signal = 9' >"$settings"
  for args in 'ip global' 'port kill 3000' 'port kill 3000 --force' go 'hd list' 'hf open' 'hr cd'; do
    # shellcheck disable=SC2086
    run -1 invoke_my $args
    [[ $output == "$settings: "*port_kill_signal* ]]
  done
  run ! grep -E '^(curl|kill|fzf)' calls
  run invoke_my doctor
  [[ $output == *"❌ $settings: "* ]]
}

interactive() {
  bash --rcfile "$HOME/.config/shell/profile" -i >shell.out 2>shell.err
}

@test "my.toml moves both path histories for the prompt, my cd, my open and my" {
  mkdir data
  printf '%s\n' 'directory_history = "~/data/visits"' "file_history = \"$HOME/data/files\"" >"$settings"
  echo text >note
  # shellcheck disable=SC2016
  printf '%s\n' 'cd "$HOME/visited"' 'EDITOR=true my open "$HOME/note"' 'my cd' 'my hd list; my hf list' |
    interactive
  diff -u <(printf '%s\n' "$HOME/visited" "$HOME") data/visits
  [[ $(grep . rows) == "$HOME" ]]
  [[ $(cat data/files) == "$HOME/note" ]]
  diff -u <(cat data/visits data/files) <(tail -3 shell.out)
  [[ ! -e .mydirs && ! -e .recent_files ]]
}

@test "a mistake in my.toml is shown once, records nothing and leaves cd, Tab and command history alone" {
  echo 'unknown = 1' >"$settings"
  printf '%s\n' '#1' 'echo one' '#2' 'echo one' >"$HISTFILE"
  # shellcheck disable=SC2016
  printf '%s\n' \
    'cdls "$HOME/visited"; echo "cdls=$?"' \
    'COMP_WORDS=(my ip ""); COMP_CWORD=2; __complete_my; echo "choices=${COMPREPLY[*]}"' \
    'ls "$HOME"/.mydirs* "$HOME/visited"' \
    ': >"$HOME/.config/my/my.toml"' \
    'pwd' |
    interactive
  cat shell.err
  [[ $(grep -Fc my.toml: shell.err) == 1 ]]
  grep -Fx cdls=0 shell.out
  grep -Fx 'choices=global local' shell.out
  [[ $(grep -Fxc 'echo one' "$HISTFILE") == 1 ]]
  grep "No such file" shell.err
  [[ $(cat .mydirs) == "$HOME/visited" ]]
}
