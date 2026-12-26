#!/usr/bin/env bats

setup() {
  script=$BATS_TEST_DIRNAME/../../scripts/check-readme-length.sh
  cd "$BATS_TEST_TMPDIR" || return
  git init -q
  mkdir gcp sub
}

# Writes a tracked file of $2 words, all on one line.
readme() {
  yes word | head -n "$2" | tr '\n' ' ' >"$1"
  git add "$1"
}

@test "passes READMEs at their limits" {
  readme README.md 450
  readme gcp/README.md 1850

  run "$script"

  [[ $status -eq 0 ]]
}

@test "reports every README over its limit, however few lines it has" {
  readme README.md 451
  readme sub/README.md 451

  run "$script"

  [[ $status -eq 1 ]]
  [[ $output == *"README.md has 451 words, over 450."* ]]
  [[ $output == *"sub/README.md has 451 words, over 450."* ]]
}
