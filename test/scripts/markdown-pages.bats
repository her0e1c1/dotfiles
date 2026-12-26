#!/usr/bin/env bats

setup() {
  script=$BATS_TEST_DIRNAME/../../scripts/check-markdown-pages.sh
  cd "$BATS_TEST_TMPDIR" || return
  git init -q
}

# Writes a tracked file of $2 words, all on one line.
page() {
  mkdir -p "$(dirname "$1")"
  yes word | head -n "$2" | tr '\n' ' ' >"$1"
  git add "$1"
}

@test "passes allowed pages at their limits" {
  page README.md 250
  page gcp/AGENTS.md 400
  page docs/cheatsheets/tmux.md 3500

  run "$script"

  [[ $status -eq 0 ]]
}

@test "reports every page over its limit, however few lines it has" {
  page README.md 251
  page docs/cheatsheets/README.md 251
  page gcp/AGENTS.md 401

  run "$script"

  [[ $status -eq 1 ]]
  [[ $output == *"README.md has 251 words, over 250."* ]]
  [[ $output == *"docs/cheatsheets/README.md has 251 words, over 250."* ]]
  [[ $output == *"gcp/AGENTS.md has 401 words, over 400."* ]]
}

@test "reports every page that no rule allows" {
  page docs/guide.md 1
  page gcp/README.md 1

  run "$script"

  [[ $status -eq 1 ]]
  [[ $output == *"docs/guide.md is a new Markdown page."* ]]
  [[ $output == *"gcp/README.md is a new Markdown page."* ]]
}
