#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" HOMEBREW_PREFIX="$BATS_TEST_TMPDIR/empty"
  export PATH="$HOME/.local/bin:$PATH"
  export HISTFILE=/dev/null
  unset RIPGREP_CONFIG_PATH
  mkdir -p "$HOME/.config/shell" "$HOME/.local/bin" "$HOME/work/.git"
  ln -s "$BATS_TEST_DIRNAME/../../home/.config/shell/"{profile,completion.sh} "$HOME/.config/shell/"
  cd "$HOME/work" || return
  printf '%s\n' first '-needle:match' >'.a:b c'
  echo '-needle' >.git/ignored
  cat >"$HOME/.local/bin/fzf" <<'SH'
#!/bin/bash
printf '%s\n' "$@" >"$HOME/args"
cat >"$HOME/candidates"
[[ ! -e "$HOME/cancel" ]] || exit 130
[[ -s "$HOME/candidates" ]] || exit 1
head -n 1 "$HOME/candidates"
SH
  chmod +x "$HOME/.local/bin/fzf"
}

@test "f passes a leading dash as a pattern and opens the matching line in a hidden file" {
  run -0 bash --rcfile "$HOME/.config/shell/profile" -ic 'EDITOR=echo; f -needle'
  [[ ${lines[-1]} == './.a:b c +2' ]]
  cmp <(printf './.a:b c\0002:-needle:match\n') "$HOME/candidates"
  grep -Fx 'Grep > ' "$HOME/args"
  grep -Fx "$HOME/work/.a:b c" "$HOME/.recent_files"
}

@test "my grep prompts for a pattern and leaves files alone on cancellation" {
  touch "$HOME/cancel"
  # shellcheck disable=SC2016
  run -130 bash -c 'source "$HOME/.config/shell/profile"; EDITOR=echo my grep' <<<needle
  [[ $output == 'Enter search word: ' && ! -e $HOME/.recent_files ]]
  [[ -s $HOME/candidates ]]
}

@test "my grep distinguishes no matches from an invalid ripgrep pattern" {
  run -1 "$BATS_TEST_DIRNAME/../../my/bin/my" grep missing
  run -2 "$BATS_TEST_DIRNAME/../../my/bin/my" grep '['
}
