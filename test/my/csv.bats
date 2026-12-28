#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
  export PATH="$BATS_TEST_TMPDIR:$PATH"
  cat >"$BATS_TEST_TMPDIR/csvlens" <<'SH'
#!/bin/bash
if (( $# )); then
  printf '[%s]\n' "$@"
else
  cat
fi
exit "${viewer_status:-0}"
SH
  chmod +x "$BATS_TEST_TMPDIR/csvlens"
}

@test "my csv view passes options and a path with spaces to csvlens" {
  run -0 "$my" csv view --filter 'New York' -- '-city data.csv'
  [[ $output == $'[--filter]\n[New York]\n[--]\n[-city data.csv]' ]]
}

@test "my csv view forwards standard input to csvlens without a filename" {
  run -0 "$my" csv view <<<$'name,count\n東京,2'
  [[ $output == $'name,count\n東京,2' ]]
}

@test "my csv view returns the csvlens exit status" {
  viewer_status=42 run -42 "$my" csv view missing.csv
}
