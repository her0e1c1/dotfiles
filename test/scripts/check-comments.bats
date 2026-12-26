#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME=$BATS_TEST_TMPDIR/home GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.org GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.org
  check=$BATS_TEST_DIRNAME/../../scripts/check-comments.sh
  git init -q -b master "$BATS_TEST_TMPDIR/repo"
  cd "$BATS_TEST_TMPDIR/repo" || return
  cat >old.sh <<'SH'
#!/usr/bin/env bash
# Print the greeting.
echo hello
SH
  git add .
  git commit -qm base
  git update-ref refs/remotes/origin/master HEAD
  git switch -qc feature
}

@test "an added comment without a reason fails with its place, its text, and the fix" {
  printf 'echo a\n  # Count the files.\necho b\n' >new.sh
  run -1 "$check"
  [[ ${lines[0]} == 'new.sh:2: # Count the files.' ]]
  [[ ${lines[1]} == *'Delete these comments'*'why:'* ]]
  ((${#lines[@]} == 2))
}

@test "committed, staged, and untracked comments are all checked" {
  echo '# Committed.' >committed.sh
  git add committed.sh
  git commit -qm add
  echo '# Staged.' >staged.sh
  git add staged.sh
  echo '# Untracked.' >untracked.sh
  run -1 "$check"
  [[ $output == *'committed.sh:1: # Committed.'* ]]
  [[ $output == *'staged.sh:1: # Staged.'* ]]
  [[ $output == *'untracked.sh:1: # Untracked.'* ]]
}

@test "comments already on master pass, and a line added to their block fails" {
  run -0 "$check"
  printf '#!/usr/bin/env bash\n# Print the greeting.\n# Then exit.\necho hello\n' >old.sh
  run -1 "$check"
  [[ ${lines[0]} == 'old.sh:3: # Then exit.' ]]
}

@test "a block whose first line starts with why: passes, continuation lines included" {
  cat >new.sh <<'SH'
# why: the API rejects more than 100 items,
# so the loop sends them in pages.
echo a
SH
  run -0 "$check"
  git add new.sh
  git commit -qm add
  printf '# why: the API rejects more than 100 items,\n# so the loop sends them in pages.\n# A later page waits for the one before it.\necho a\n' >new.sh
  run -0 "$check"
}

@test "a block that cites a URL or an issue passes" {
  printf '# Upstream bug.\n# See https://example.org/bug.\necho a\n' >url.sh
  printf '# Pinned until (#123) is fixed.\necho a\n' >issue.sh
  run -0 "$check"
}

@test "tool directives pass without a reason" {
  printf '#!/usr/bin/env bash\n# shellcheck disable=SC2034\nx=1\n' >tool.sh
  printf '# bats file_tags=host\n' >tagged.bats
  printf '//go:build linux\n\npackage main\n' >main.go
  printf '# syntax=docker/dockerfile:1\nFROM scratch\n' >Dockerfile
  run -0 "$check"
}

@test "a separator fails even inside a block with a reason" {
  printf '# why: the steps below need root.\n# =====\necho a\n# --- Setup ---\necho b\n' >new.sh
  run -1 "$check"
  [[ ${lines[0]} == 'new.sh:2: # =====' ]]
  [[ ${lines[1]} == 'new.sh:4: # --- Setup ---' ]]
  ((${#lines[@]} == 3))
}

@test "a comment that moved to another file passes, even into another language" {
  git rm -q old.sh
  printf 'greet() {\n  # Print the greeting.\n  echo hello\n}\n' >greet.sh
  printf 'package main\n\n// Print the greeting.\nfunc greet() {}\n' >greet.go
  run -0 "$check"
}

@test "lines inside a heredoc are data, and the comment after it is checked" {
  cat >new.sh <<'SH'
cat <<'EOF' <<-END
# first document
EOF
	# second document
	END
# After the heredocs.
SH
  run -1 "$check"
  [[ ${lines[0]} == 'new.sh:6: # After the heredocs.' ]]
  ((${#lines[@]} == 2))
}

@test "each file type uses its own comment syntax, and trailing comments and documentation pass" {
  printf 'package main\n\n// Run the server.\nfunc main() {}\n' >main.go
  printf -- '-- Load the plugins.\nrequire("x")\n' >init.lua
  printf 'jobs:\n  # Run the tests.\n  test: {}\n' >ci.yaml
  printf 'echo a # Print a.\n' >trailing.sh
  printf '# Title\n' >README.md
  printf '# Set the name.\nNAME=\n' >.env.example
  mkdir -p home/.config/my
  printf '# Pick the theme.\ntheme = "dark"\n' >home/.config/my/my.toml
  run -1 "$check"
  [[ $output == *'main.go:3: // Run the server.'* ]]
  [[ $output == *'init.lua:1: -- Load the plugins.'* ]]
  [[ $output == *'ci.yaml:2: # Run the tests.'* ]]
  ((${#lines[@]} == 4))
}
