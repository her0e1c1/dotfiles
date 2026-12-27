#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
  unset RIPGREP_CONFIG_PATH
  export HOME="$BATS_TEST_TMPDIR" PATH="$BATS_TEST_TMPDIR:$PATH"
  cd "$HOME" || return
  cat >fzf <<'SH'
#!/bin/bash
printf '[%s]\n' "$@" >&2
cat >candidates
head -n 1 candidates
exit "${picker_status:-0}"
SH
  cat >./tput <<'SH'
#!/bin/bash
[[ $1 == cols ]] && echo 93
SH
  cat >glow <<'SH'
#!/bin/bash
printf '[%s]\n' "$@"
SH
  chmod +x fzf tput glow
  echo 'Guide' >'a Guide.md'
  echo 'guide' >b.md
  echo 'Guide' >.hidden.md
  echo 'Guide' >other.txt
}

@test "my md opens the first argument directly even with a leading dash and extra arguments" {
  touch -- '-notes here.txt'
  run -0 "$my" md -- '-notes here.txt' extra
  [[ $output == $'[--tui]\n[--width]\n[93]\n[--]\n[-notes here.txt]' && ! -e candidates ]]
}

@test "my md lists Markdown files by path and passes the selection to glow" {
  run -0 --separate-stderr "$my" md
  [[ $stderr == $'[--select-1]\n[--exit-0]\n[--prompt]\n[Markdown > ]' ]]
  [[ $(<candidates) == $'.hidden.md\na Guide.md\nb.md' ]]
  [[ $output == $'[--tui]\n[--width]\n[93]\n[--]\n[.hidden.md]' ]]
}

@test "my md prefers a single path match and otherwise merges smart-case content matches" {
  run -0 "$my" md guide
  [[ $(<candidates) == 'a Guide.md' ]]
  touch 'z guide.md'
  run -0 "$my" md guide
  [[ $(<candidates) == $'.hidden.md\na Guide.md\nb.md\nz guide.md' ]]
  run -0 "$my" md 'G[u]ide$'
  [[ $(<candidates) == $'.hidden.md\na Guide.md' ]]
}

@test "my md skips glow on cancellation, no matches and invalid patterns" {
  picker_status=130 run -130 "$my" md
  [[ $output != *'[--tui]'* ]]
  run -1 "$my" md missing
  [[ $output != *'[--tui]'* ]]
  run -2 "$my" md '['
  [[ $output != *'[--tui]'* ]]
}

@test "my md keeps readable content matches despite an unreadable directory and file" {
  mkdir locked
  echo hello >readme.md
  chmod 000 locked b.md
  run --separate-stderr "$my" md hello
  chmod 700 locked
  [[ $status == 0 && $output == *'[readme.md]' ]]
  [[ $stderr == *locked* && $stderr == *b.md* ]]
}

@test "my md keeps path matches when no readable content matches" {
  touch topic1.md topic2.md
  chmod 000 b.md
  run -0 "$my" md topic extra
  [[ $(<candidates) == $'topic1.md\ntopic2.md' ]]
}

@test "my md rejects invalid patterns even with no Markdown files" {
  mkdir empty
  cd empty || return
  run -2 "$my" md '['
  [[ ! -e candidates ]]
}
