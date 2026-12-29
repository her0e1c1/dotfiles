#!/usr/bin/env bats

setup() {
  script=$BATS_TEST_DIRNAME/../../scripts/check-markdown-pages.sh
  cd "$BATS_TEST_TMPDIR" || return
  git init -q
}

page() {
  mkdir -p "$(dirname "$1")"
  yes word | head -n "$2" | tr '\n' ' ' >"$1"
  git add "$1"
}

@test "counts UTF-8 characters, spaces and newlines in AGENTS.md at any depth" {
  mkdir -p a/b
  printf '%998s字\n' x >AGENTS.md
  cp AGENTS.md a/b/AGENTS.md
  git add AGENTS.md a/b/AGENTS.md

  run env LC_ALL=C "$script"

  [[ $status -eq 0 ]]

  printf '\n' >>AGENTS.md
  printf '字' >>a/b/AGENTS.md

  run env LC_ALL=C "$script"

  [[ $status -eq 1 ]]
  [[ ${lines[0]} == "AGENTS.md has 1001 characters, over 1000."* ]]
  [[ ${lines[1]} == "a/b/AGENTS.md has 1001 characters, over 1000."* ]]
}

@test "passes allowed pages at their word limits" {
  page README.md 250
  page docs/cheatsheets/tmux.md 3500

  run "$script"

  [[ $status -eq 0 ]]
}

@test "reports every page over its limit, however few lines it has" {
  page README.md 251
  page docs/cheatsheets/README.md 251
  page docs/cheatsheets/AGENTS.md 201

  run "$script"

  [[ $status -eq 1 ]]
  [[ $output == *"README.md has 251 words, over 250."* ]]
  [[ $output == *"docs/cheatsheets/README.md has 251 words, over 250."* ]]
  [[ $output == *"docs/cheatsheets/AGENTS.md has 1005 characters, over 1000."* ]]
}

@test "reports every page that no rule allows" {
  page docs/guide.md 1
  page gcp/README.md 1

  run "$script"

  [[ $status -eq 1 ]]
  [[ $output == *"docs/guide.md is a new Markdown page."* ]]
  [[ $output == *"gcp/README.md is a new Markdown page."* ]]
}
