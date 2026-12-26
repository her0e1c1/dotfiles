#!/usr/bin/env bats

# Test the environment that the profile sets: the order of PATH in nested shells, and which
# variables it passes on to the programs that the shell starts.

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  mkdir -p "$HOME/.config"
  ln -s "$(cd -- "$BATS_TEST_DIRNAME/../../home/.config/shell" && pwd)" "$HOME/.config/shell"

  # Stands in for Homebrew, which Linux lacks.
  brew="$BATS_TEST_TMPDIR/brew"
  mkdir -p "$brew/bin"
  cat >"$brew/bin/brew" <<STUB
#!/bin/sh
echo 'export HOMEBREW_PREFIX="$brew" PATH="$brew/bin:$brew/sbin:\$PATH"'
STUB
  chmod +x "$brew/bin/brew"

  system=/usr/local/bin:/usr/bin:/bin
  tools="$HOME/.local/share/mise/shims:$HOME/.local/bin:$brew/bin:$brew/sbin:/opt/homebrew/opt/make/libexec/gnubin"
}

# Prints the PATH that the profile leaves, from an inherited PATH $1. The options $2... go to Bash,
# which is Bash 3.2 at /bin/bash on macOS. HOMEBREW_PREFIX, if set, is inherited too.
profile_path() {
  # shellcheck disable=SC2016
  env -i HOME="$HOME" PATH="$1" ${HOMEBREW_PREFIX:+HOMEBREW_PREFIX="$HOMEBREW_PREFIX"} \
    /bin/bash --noprofile --norc "${@:2}" -c '. ~/.config/shell/profile; echo "$PATH"'
}

expect_path() {
  diff -u -L expected -L actual <(tr : '\n' <<<"$1") <(tr : '\n' <<<"$2")
}

@test "the first shell puts the tool directories ahead of the system directories" {
  expect_path "$tools:$system" "$(unset HOMEBREW_PREFIX && profile_path "$system:$brew/bin" -l)"
}

@test "gcp resolves to the dotfiles launcher even when Homebrew installs GNU cp as gcp" {
  mkdir -p "$HOME/.local/bin"
  ln -s "$BATS_TEST_DIRNAME/../../home/.local/bin/gcp" "$HOME/.local/bin/gcp"
  ln -s /bin/cp "$brew/bin/gcp"

  login_path=$(unset HOMEBREW_PREFIX && profile_path "$system:$brew/bin" -l)
  [[ $(PATH="$login_path" command -v gcp) == "$HOME/.local/bin/gcp" ]]
}

@test "google_cloud_platform is an alias for gcp in interactive Bash" {
  run /bin/bash --rcfile "$HOME/.config/shell/profile" -ic 'alias google_cloud_platform'
  grep -Fxq "alias google_cloud_platform='gcp'" <<<"$output"
}

# path_helper, which /etc/profile runs on macOS, puts the system directories first.
@test "a nested login shell puts the tool directories back at the front, each once" {
  expect_path "$tools:$system:/other" "$(HOMEBREW_PREFIX=$brew profile_path "$system:$tools:/other" -l)"
}

@test "a nested shell that is no login shell keeps an activated virtualenv first" {
  expect_path "/venv/bin:$tools:$system" "$(HOMEBREW_PREFIX=$brew profile_path "/venv/bin:$tools:$system")"
}

@test "the profile keeps its own variables out of the environment of other programs" {
  # The second line runs after the first prompt, which sets PS1.
  # shellcheck disable=SC2016
  run env -i HOME="$HOME" PATH="$PATH" /bin/bash --rcfile ~/.config/shell/profile -i <<'INPUT'
:
for name in __my_bin HISTCONTROL HISTIGNORE PS1; do echo "$name ${!name:+set} $(printenv "$name")"; done
INPUT
  echo "$output"
  for name in __my_bin HISTCONTROL HISTIGNORE PS1; do
    grep -qx "$name set " <<<"$output" || return
  done
}

@test "a nested Bash without startup files keeps the history longer than its default of 500 lines" {
  seq -f 'echo %g' 600 >"$HOME/.bash_history"
  env -i HOME="$HOME" PATH="$PATH" /bin/bash --rcfile ~/.config/shell/profile -i <<<'bash --norc --noprofile -i </dev/null'
  [[ $(wc -l <"$HOME/.bash_history") -ge 600 ]]
}

@test "the profile sets LANG and leaves a single locale category to the user" {
  # shellcheck disable=SC2016
  run env -i HOME="$HOME" PATH="$PATH" LC_TIME=C \
    /bin/bash -c '. ~/.config/shell/profile; env | grep -E "^(LANG|LC_)" | sort'
  diff -u - <(echo "$output") <<<$'LANG=C.UTF-8\nLC_TIME=C'
}

@test "the profile exports adaptive height, inline counts and list navigation for fzf" {
  run env -i HOME="$HOME" PATH="$PATH" \
    /bin/bash -c '. ~/.config/shell/profile; printenv FZF_DEFAULT_OPTS'
  [[ " $output " == *" --height=~70% "* ]]
  [[ " $output " == *" --min-height=0 "* ]]
  [[ " $output " == *" --info=inline-right "* ]]
  [[ " $output " == *" --no-separator "* ]]
  [[ " $output " == *" --highlight-line "* ]]
  [[ " $output " == *" --cycle "* ]]
  [[ " $output " == *" --scroll-off=3 "* ]]
}
