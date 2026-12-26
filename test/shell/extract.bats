#!/usr/bin/env bats

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  mkdir "$HOME"
  cd -- "$BATS_TEST_TMPDIR" || return
  echo hello >note
}

extract() {
  /bin/bash -c '. "$0" >/dev/null; extract "$1"' \
    "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" "$1"
}

@test "extract unpacks tar archives under their long and short names" {
  tar cf note.tar note
  tar czf note.tar.gz note
  tar cJf note.tar.xz note
  tar cjf note.tar.bz2 note
  cp note.tar.gz note.tgz
  cp note.tar.xz note.txz
  cp note.tar.bz2 note.tbz
  cp note.tar.bz2 note.tbz2
  for archive in note.*; do
    echo "$archive"
    rm note
    extract "$archive"
    [[ $(<note) == hello ]]
  done
}

@test "extract refuses an unknown format" {
  run extract note.unknown
  [[ $status -eq 1 ]]
  [[ $output == "Unknown archive format: note.unknown" ]]
}
