#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE TMUX TMUX_PANE
  export HOME="$BATS_TEST_TMPDIR/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  mkdir -p "$HOME/bin" "$HOME/work/sub"
  export PATH="$HOME/bin:$PATH"
  cd -- "$HOME/work" || return
  cat >"$HOME/bin/tmux" <<'SH'
#!/bin/bash
case "$*" in
"list-panes -a -F "*)
  [[ -n $TMUX ]] || exit 9
  printf '%%1\t30\tapp:0.0\n%%2\t20\tdev:1.0\n'
  ;;
"capture-pane -p -J -S - -t %1") echo 'http://localhost:3000' ;;
"capture-pane -p -J -S - -t %2") printf '%s\n' before 'https://example.org/shared' after ;;
*) exit 8 ;;
esac
SH
  cat >"$HOME/bin/fzf" <<'SH'
#!/bin/bash
printf '%s\n' "$@" >"$HOME/options"
tr '\000' '\n' >"$HOME/rows"
[[ -f $HOME/selection ]] || exit 130
cat "$HOME/selection"
SH
  cat >"$HOME/bin/wslview" <<'SH'
#!/bin/bash
printf '%s\n' "$@" >>"$HOME/opened"
SH
  cat >"$HOME/bin/pbcopy" <<'SH'
#!/bin/bash
cat >"$HOME/clipboard"
SH
  chmod +x "$HOME/bin/"*
}

@test "my url searches every pane, worktree files from the root and messages on other branches" {
  export TMUX=local TMUX_PANE=%2
  git init -q -b main
  printf '%s\n' 'https://example.org/shared' '[Docs](https://example.org/guide)' >'a file.md'
  git add 'a file.md'
  git -c user.name=test -c user.email=test@example.org commit -qm initial
  git switch -qc topic
  git -c user.name=test -c user.email=test@example.org commit --allow-empty -qm 'Changes' -m 'See https://example.org/old'
  hash=$(git rev-parse --short HEAD)
  git switch -q main
  echo https://example.org/new >new
  echo private >.gitignore
  echo https://example.org/private >private
  printf '\0https://example.org/binary\n' >binary
  cd sub || return
  printf '\0%s\0%s\0' 'http://localhost:3000' 'https://example.org/old' >"$HOME/selection"
  run -0 "$my" url --print api docs
  [[ $output == $'http://localhost:3000\nhttps://example.org/old' && ! -e $HOME/opened ]]
  grep -Fxq 'api docs' "$HOME/options"
  grep -Fxq -- '--multi' "$HOME/options"
  grep -Fq 'Tab: select multiple' "$HOME/options"
  grep -Fq 'Enter: print' "$HOME/options"
  grep -Fxq -- '--accept-nth=2' "$HOME/options"
  grep -Fxq 'ctrl-y' "$HOME/options"
  grep -Fxq -- '--preview' "$HOME/options"
  cut -f1,2 "$HOME/rows" | grep '^\[' >"$HOME/sources"
  diff -u <(printf '%s\t%s\n' \
    '[tmux] dev:1.0' 'https://example.org/shared' \
    '[tmux] app:0.0' 'http://localhost:3000' \
    '[repo] a file.md:2' 'https://example.org/guide' \
    '[repo] new:1' 'https://example.org/new' \
    "[git] $hash" 'https://example.org/old') "$HOME/sources"
}

@test "Enter opens each selection as a single argument and Ctrl-Y copies one URL per line outside tmux" {
  git init -q -b main
  local first='http://localhost:8080/' second="https://example.org/?a=\$(id)&b=2"
  printf '%s\n' "$first" "$second" >links
  printf '\0%s\0%s\0' "$second" "$first" >"$HOME/selection"
  run -0 "$my" url
  grep -Fq 'Enter: open' "$HOME/options"
  diff -u <(printf '%s\n' "$second" "$first") "$HOME/opened"
  printf 'ctrl-y\0%s\0%s\0' "$first" "$second" >"$HOME/selection"
  run -0 "$my" url
  cmp <(printf '%s\n%s' "$first" "$second") "$HOME/clipboard"
  diff -u <(printf '%s\n' "$second" "$first") "$HOME/opened"
}

@test "tmux works outside Git and cancelling leaves the browser and clipboard alone" {
  export TMUX=local
  run -0 "$my" url
  [[ -z $output && -f $HOME/rows && ! -e $HOME/opened && ! -e $HOME/clipboard ]]
}

@test "unexpected keys and unlisted or repeated URLs abort the entire selection" {
  export TMUX=local
  for key in ctrl-x ctrl-y ''; do
    printf '%s\0http://localhost:3000\0https://unlisted.example/\0' "$key" >"$HOME/selection"
    run -1 "$my" url
    [[ $output == 'Unexpected selection from fzf.' ]]
  done
  printf '\0http://localhost:3000\0http://localhost:3000\0' >"$HOME/selection"
  run -1 "$my" url
  printf 'ctrl-x\0http://localhost:3000\0' >"$HOME/selection"
  run -1 "$my" url
  [[ ! -e $HOME/opened && ! -e $HOME/clipboard ]]
}

@test "an empty worktree with no commits does not start fzf" {
  git init -q -b main
  run -1 "$my" url
  [[ $output == 'my url: no HTTP or HTTPS URLs found in tmux or the current repository' && ! -e $HOME/options ]]
}
