#!/usr/bin/env bats

setup() {
  script=$BATS_TEST_DIRNAME/../../scripts/check-readme-length.sh
  cd "$BATS_TEST_TMPDIR" || return
  git init -q
  mkdir sub
}

# Writes a tracked file of $2 words, all on one line.
readme() {
  yes word | head -n "$2" | tr '\n' ' ' >"$1"
  git add "$1"
}

@test "passes a README at the limit" {
  readme README.md 250

  run "$script"

  [[ $status -eq 0 ]]
}

@test "reports every README over its limit, however few lines it has" {
  readme README.md 251
  readme sub/README.md 251

  run "$script"

  [[ $status -eq 1 ]]
  [[ $output == *"README.md has 251 words, over 250."* ]]
  [[ $output == *"sub/README.md has 251 words, over 250."* ]]
}
