#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME=$BATS_TEST_TMPDIR/home GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.org GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.org
  check=$BATS_TEST_DIRNAME/../../scripts/check-comments.sh
  git init -q -b master "$BATS_TEST_TMPDIR/repo"
  cd "$BATS_TEST_TMPDIR/repo" || return
}

@test "a comment fails with its place, its text, and the fix" {
  printf 'echo a\n  # Count the files.\necho b\n' >new.sh
  git add new.sh
  run -1 "$check"
  [[ ${lines[0]} == 'new.sh:2: # Count the files.' ]]
  [[ ${lines[1]} == *'Delete these comments'* ]]
  ((${#lines[@]} == 2))
}

@test "committed and staged comments are both checked" {
  echo '# Committed.' >committed.sh
  git add committed.sh
  git commit -qm add
  echo '# Staged.' >staged.sh
  git add staged.sh
  run -1 "$check"
  [[ $output == *'committed.sh:1: # Committed.'* ]]
  [[ $output == *'staged.sh:1: # Staged.'* ]]
}

@test "no reason, link, issue number, or separator makes a comment pass" {
  printf '# why: the API needs it.\n# See https://example.org/bug.\n# Pinned until #123.\n# =====\n#\necho a\n' >new.sh
  git add new.sh
  run -1 "$check"
  ((${#lines[@]} == 6))
}

@test "a comment inside a heredoc fails" {
  printf 'cat <<EOF\n# Document.\nEOF\n' >doc.sh
  git add doc.sh
  run -1 "$check"
  [[ ${lines[0]} == 'doc.sh:2: # Document.' ]]
}

@test "a shebang, ShellCheck and go:embed directives, and Bats tags pass" {
  printf '#!/usr/bin/env bash\n# shellcheck disable=SC2034\nx=1\n' >tool.sh
  printf '# bats file_tags=host\n' >tagged.bats
  printf 'package main\n\n//go:embed init.bash\nvar bashInit string\n' >init.go
  git add tool.sh tagged.bats init.go
  run -0 "$check"
}

@test "each file type uses its own comment syntax, and trailing comments and documentation pass" {
  printf 'package main\n\n// Run the server.\nfunc main() {}\n' >main.go
  printf -- '-- Load the plugins.\nrequire("x")\n' >init.lua
  printf '" Show numbers.\nset number\n' >.vimrc
  printf 'jobs:\n  # Run the tests.\n  test: {}\n' >ci.yaml
  printf 'echo a # Print a.\ncmd \\\n  --flag\n' >trailing.sh
  printf '# Title\n' >README.md
  printf '# Set the name.\nNAME=\n' >.env.example
  printf '# Generated.\n' >tool.lock
  mkdir -p home/.config/my
  printf '# Pick the theme.\ntheme = "dark"\n' >home/.config/my/my.toml
  git add .
  run -1 "$check"
  [[ $output == *'main.go:3: // Run the server.'* ]]
  [[ $output == *'init.lua:1: -- Load the plugins.'* ]]
  [[ $output == *'.vimrc:1: " Show numbers.'* ]]
  [[ $output == *'ci.yaml:2: # Run the tests.'* ]]
  ((${#lines[@]} == 5))
}

@test "a CHEATS: line passes only in a file that the cheatsheets are generated from" {
  mkdir -p home
  printf '# CHEATS: Split the pane\n' >home/.tmux.conf
  printf '# CHEATS: Say hello\n' >other.sh
  git add .
  run -1 "$check"
  [[ ${lines[0]} == 'other.sh:1: # CHEATS: Say hello' ]]
  ((${#lines[@]} == 2))
}
