#!/usr/bin/env bats

# Test the origin URL in the prompt. A URL that holds a password or token must not show it, because
# the prompt ends up in screenshots, shared screens, and pasted logs.

setup() {
  # Ignore the user's Git settings, and the repository that a Git hook exports.
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$BATS_TEST_TMPDIR/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  mkdir -p "$HOME/.config"
  ln -s "$(cd -- "$BATS_TEST_DIRNAME/../home/.config/shell" && pwd)" "$HOME/.config/shell"

  git init -q -b master "$BATS_TEST_TMPDIR/repo"
  cd -- "$BATS_TEST_TMPDIR/repo" || return
  git remote add origin unset
}

# Prints the URL that the prompt of an interactive shell shows when origin is $1. /bin/bash is
# Bash 3.2 on macOS, while bats runs in the first bash on PATH.
prompt_url() {
  git remote set-url origin "$1"
  /bin/bash --rcfile "$HOME/.config/shell/profile" -i </dev/null 2>&1 |
    sed $'s/\e\\[[0-9;]*m//g; s/\r$//' | sed -n 's/.* \[master:\(.*\)]$/\1/p'
}

# Reads lines of "<origin> <URL that the prompt must show>".
expect_prompt_urls() {
  local origin want
  while read -r origin want; do
    diff -u -L "$origin: expected" -L "$origin: actual" <(echo "$want") <(prompt_url "$origin")
  done
}

@test "the prompt hides credentials in the origin URL" {
  expect_prompt_urls <<'URLS'
https://user:token@host.invalid/o/r.git https://host.invalid/o/r.git
https://token@host.invalid/o/r.git https://host.invalid/o/r.git
https://user:to/ken@host.invalid/o/r.git https://host.invalid/o/r.git
https://user:to@ken@host.invalid/o/r.git https://host.invalid/o/r.git
https://user:to://ken@host.invalid:8443/o/r.git https://host.invalid:8443/o/r.git
ssh://user:token@host.invalid/o/r.git ssh://host.invalid/o/r.git
URLS
}

@test "the prompt shows an origin URL without credentials as it is" {
  expect_prompt_urls <<'URLS'
https://host.invalid/o/r.git https://host.invalid/o/r.git
https://host.invalid:8443/o/r.git https://host.invalid:8443/o/r.git
git@host.invalid:o/r.git git@host.invalid:o/r.git
/srv/git/r.git /srv/git/r.git
URLS
}
