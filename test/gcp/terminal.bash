in_prompted_terminal() {
  local log=$BATS_TEST_TMPDIR/terminal done=$BATS_TEST_TMPDIR/terminal-done
  : >"$log"
  rm -f "$done"
  {
    local answer asked=0
    while IFS= read -r answer; do
      asked=$((asked + 1))
      until (($(grep -oE '\[y/N\] |continue: ' "$log" | wc -l) >= asked)); do
        [[ ! -e $done ]] || exit 0
        sleep 0.05
      done
      printf '%s\n' "$answer"
    done
  } | {
    local status=0
    timeout 5s script -qfec "$1" "$log" || status=$?
    : >"$done"
    return "$status"
  }
}
