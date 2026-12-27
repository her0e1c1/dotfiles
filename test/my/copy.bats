#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
  cd "$BATS_TEST_TMPDIR" || return
  mkdir bin
  cat >bin/clip.exe <<'SH'
#!/bin/bash
printf '%s\n' "${0##*/}" "$@" >args
/bin/cat >clipboard
SH
  chmod +x bin/clip.exe
}

@test "my copy prefers pbcopy and passes through its arguments and input bytes" {
  ln -s clip.exe bin/pbcopy
  printf '日本語\n\n' >input
  run -0 env PATH="$PWD/bin" "$my" copy -- -pboard find <input
  diff -u <(printf '%s\n' pbcopy -pboard find) args
  cmp input clipboard
}

@test "my copy feeds clip.exe UTF-16LE without a BOM or extra newline" {
  printf 'A日😀' | env PATH="$PWD/bin" "$my" copy
  cmp <(printf '\101\000\345\145\075\330\000\336') clipboard
}

@test "my copy reports missing tools and propagates clipboard failure" {
  mv bin/clip.exe capture
  run -1 env PATH="$PWD/bin" "$my" copy </dev/null
  [[ $output == *pbcopy*clip.exe* ]]
  printf '%s\n' '#!/bin/bash' 'exit 42' >bin/pbcopy
  chmod +x bin/pbcopy
  run -42 env PATH="$PWD/bin" "$my" copy </dev/null
}
